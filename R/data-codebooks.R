# -- Codebook parsing + column matching (used by codebook_check) ---------------
#
# Ported from datacheck's 2_codebook_label.R / helper.R. The rules-only path
# (structured CSV/Excel, haven embedded labels, rich-text extraction, exact and
# normalised name matching) runs with `llm_use(FALSE)`; the LLM tiers (parsing
# unstructured codebooks, fuzzy column matching, semantic label merging) are
# gated behind `llm_use(TRUE)` in codebook_check.R.

# Normalise a variable/column name for matching: lowercase, underscores -> space,
# collapse whitespace, strip leading/trailing dots.
normalize_varname <- function(x) {
  x <- tolower(x)
  x <- trimws(x)
  x <- gsub("[_]+", " ", x)
  x <- gsub("\\s+", " ", x)
  x <- gsub("^[.]+|[.]+$", "", x)
  trimws(x)
}

# Reduce each word of an already-lowercased, punctuation-stripped label to its
# Porter stem (SnowballC), falling back to a crude trailing-"s" stripper when
# SnowballC is unavailable so matching still runs in minimal environments.
.stem_words <- local({
  have_snowball <- NULL
  function(s) {
    if (is.null(have_snowball))
      have_snowball <<- requireNamespace("SnowballC", quietly = TRUE)
    words <- strsplit(s, " ", fixed = TRUE)[[1]]
    words <- words[nzchar(words)]
    if (length(words) == 0) return("")
    if (isTRUE(have_snowball)) {
      stemmed <- tryCatch(SnowballC::wordStem(words, language = "porter"),
                          error = function(e) NULL)
      if (!is.null(stemmed)) return(paste(stemmed, collapse = " "))
    }
    paste(sub("^([a-z]{7,})s$", "\\1", words, perl = TRUE), collapse = " ")
  }
})

# Normalise a label for semantic-equivalence comparison: strip possessives and
# punctuation, Porter-stem each word, collapse whitespace. So "Participants'
# responses" and "Participant response" normalise to the same string.
normalize_label <- function(x) {
  x <- tolower(x)
  x <- gsub("'s|\u2019s|\u2018s", "", x, perl = TRUE)
  x <- gsub("[^a-z0-9 ]", " ", x)
  x <- gsub("\\s+", " ", trimws(x))
  vapply(x, .stem_words, character(1), USE.NAMES = FALSE)
}

# Scan a data.frame's headers for a "variable name" column and a "label" column.
# Returns list(var_col, lab_col) or NULL.
# Normalise a header cell for matching: lowercase, and collapse EVERY run of
# punctuation/whitespace to one space. This is what makes the matching
# separator-insensitive, so "variable_name", "variable name", "variable-name"
# and "Variable.Name" are one case rather than four alternations. Harvesting the
# real headers from the corpus showed 968 distinct spellings across 2280 header
# cells, so enumerating literal forms does not scale -- normalise, then match a
# compact word set.
.normalize_header <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("[^a-z0-9]+", " ", x)
  trimws(gsub("\\s+", " ", x))
}

# Header words naming the VARIABLE column and the LABEL column. Both are matched
# against .normalize_header() output, and both tolerate an optional plural -- real
# codebooks write "Variable Names" (the whole Project Implicit IAT corpus) as
# often as "Variable Name".
#
# The two sets are deliberately DISJOINT except for "label", which is genuinely
# ambiguous in the wild ("Variable Names | Label" means label; "Variable | Label"
# could mean either). It is assigned to the LABEL role because in every corpus
# file carrying a bare "label" header there is also a separate, more specific
# variable column, so reading it as the label is correct there and the variable
# column is still found. Keep any new word in exactly one of these.
.cb_var_header_re <- paste0(
  "^(variable|variables|var|vars|varname|varnames|item|items|",
  "field|fields|column|columns|name|names|code|codes|id)$",
  "|^(variable|var|item|field|column|col) (name|names)$")
# "question" and "questions" are label words in their own right (a codebook whose
# only text column is the item's question), not just qualifiers -- the original
# list carried bare "question", and dropping it silently pushed such files onto
# the positional fallback.
.cb_lab_header_re <- paste0(
  "^((variable|var|item|question|response|full|general|specific|short|long) )?",
  "(label|labels|description|descriptions|desc|definition|definitions|meaning|",
  "explanation|explanations|text|wording|interpretation|details|content)$",
  "|^(questions?)$",
  # "full name" is a LABEL ("Variable | Full name | Scale" in the corpus), but
  # bare "name" is a VARIABLE word, so it cannot be reached via the qualifier
  # group above without making every "* name" a label. Listed explicitly.
  "|^((full|long|complete) names?)$")

.find_codebook_cols <- function(col_names) {
  nm <- .normalize_header(col_names)
  # The variable column must not also read as a label ("variable label" names a
  # label, not the variable itself), so label-matching names are excluded first.
  is_lab <- grepl(.cb_lab_header_re, nm, perl = TRUE)
  var_col <- col_names[grepl(.cb_var_header_re, nm, perl = TRUE) & !is_lab][1]
  lab_col <- col_names[is_lab][1]
  if (is.na(var_col) || is.na(lab_col)) return(NULL)
  list(var_col = var_col, lab_col = lab_col)
}

# Empty codebook-variable table (the canonical column set). The DDI-derived
# per-variable properties (value_labels, missing_values, question,
# carried as extra columns; they default to NA and only populate when a source
# supplies them.
.empty_codebook_vars <- function() {
  data.frame(
    codebook_variable = character(0), label = character(0),
    codebook_source = character(0), group = character(0),
    value_labels = character(0), missing_values = character(0),
    question = character(0),
    coding_instructions = character(0),
    parse_method = character(0),
    paper_id = character(0)
  )
}

# A short, human-readable slug used as BOTH the OSD `code` and the on-disk file
# name (scales/<slug>.osd). Lowercase words joined by underscores, from the scale
# NAME when it has one (PANAS -> "positive_and_negative_affect_schedule"), else
# from the column prefix/abbreviation (unnamed block -> "response"). Capped at a
# word boundary so the file name stays reasonable; the full name is kept in
# scale_info$name. Provenance is NOT encoded in the slug (it lives in
# metacheck$scale_source) -- the slug is just a stable, readable identifier.
.osd_slug <- function(name = NULL, prefix = NULL, max_chars = 60L) {
  x <- if (!is.null(name) && !is.na(name) && nzchar(name)) name else prefix %||% ""
  x <- tolower(gsub("[^A-Za-z0-9]+", "_", x))
  x <- gsub("^_+|_+$", "", x)
  if (!nzchar(x)) return("scale")
  if (nchar(x) > max_chars) {
    trunc <- substr(x, 1, max_chars)
    at <- regexpr("_[^_]*$", trunc)          # trim back to last full word
    if (at > 1) trunc <- substr(trunc, 1, at - 1L)
    x <- gsub("_+$", "", trunc)
  }
  if (!nzchar(x)) "scale" else x
}

# A code valid under the OpenScales OSD spec: uppercase letters, digits, and
# hyphens only. Capped at 40 characters (at a hyphen boundary where possible):
# an over-long "code" comes from a self-generated LLM label that is really a
# sentence, not an instrument name -- the full text is kept in scale_info$name.
.osd_safe_code <- function(x, max_chars = 40L) {
  x <- toupper(gsub("[^A-Za-z0-9]+", "-", x %||% ""))
  x <- gsub("^-+|-+$", "", x)
  if (!nzchar(x)) return("SCALE")
  if (nchar(x) > max_chars) {
    trunc <- substr(x, 1, max_chars)
    at <- regexpr("-[^-]*$", trunc)          # trim back to last full token
    if (at > 1) trunc <- substr(trunc, 1, at - 1L)
    x <- gsub("-+$", "", trunc)
  }
  if (!nzchar(x)) "SCALE" else x
}

# Mint the OSD `code` and provenance for one identified scale. The `code` is a
# short, readable slug: the scale NAME when it has one (PANAS ->
# "positive_and_negative_affect_schedule"), else the column prefix (unnamed block
# -> "response"). .scales_to_osd() writes it as scale_info$code unless the
# scale is a known OpenScales instrument (`ref_code`), whose own code is then
# used. Provenance is NOT encoded in the slug -- it is carried in the
# returned `source` (dictionary / manuscript / topic / self_generated / unnamed_block),
# which the record's `_metacheck` block records. Three levels of trust:
#   * dictionary     -- matched a known instrument (OpenScales / curated).
#   * manuscript     -- a real instrument named in the paper.
#   * topic          -- what the paper says is measured, NOT an instrument.
#   * self_generated -- an LLM-inferred construct label, NOT a named instrument.
#   * column_names   -- the words the columns' names begin with.
#   * unnamed_block  -- a set of columns detected as a scale, unnamed.
# A scale with a name and no other source is one named in the manuscript; a
# scale without a name is always an unnamed one.
# `prefix` is the column abbreviation, used when the scale has no name. Shared by
# codebook_check (writing .osd files) and psychds-convert (cross-referencing
# variables to a scale code), so it lives here rather than in the module. Returns
# list(code, source, provenance).
.osd_code_and_provenance <- function(scale, prefix, scale_source, dict) {
  src <- scale_source %||% ""
  in_dict <- FALSE
  if (!is.na(scale) && nzchar(scale)) {
    # the same name apart from capitals, punctuation, a plural s and the word
    # "version" (.scale_name_key(), #850)
    i <- which(.scale_name_keys_of(dict$name) == .scale_name_key(scale))
    if (length(i)) in_dict <- TRUE
  }
  # Slug from the name when present, else the column prefix. Same value regardless
  # of provenance -- the slug is a readable identifier, not a trust marker.
  code <- .osd_slug(name = scale, prefix = prefix)
  # The UPSTREAM OpenScales code, when this scale has a reference definition.
  # Kept separate from `code`: the slug names the file and stays readable and
  # stable for every scale, while ref_code is a join key into scale_meta /
  # scale_items and exists only for dictionary instruments.
  ref_code <- .scale_ref_code(scale, dict)

  if (in_dict) {
    list(code = code, ref_code = ref_code, source = "dictionary",
         provenance = "Matched a known instrument in metacheck's scale dictionary (OpenScales-derived or curated).")
  } else if (identical(src, "topic")) {
    list(code = code, ref_code = NA_character_, source = "topic",
         provenance = "Named after what the paper says the items measure (a topic, such as a construct or a condition), NOT a recognised instrument: the name has no word for a kind of instrument and is not in metacheck's lists.")
  } else if (identical(src, "self_generated")) {
    list(code = code, ref_code = NA_character_, source = "self_generated",
         provenance = "This label was GENERATED BY metacheck from the item wording. It is NOT a recognised named instrument, only metacheck's inference of what the items measure.")
  } else if (identical(src, "column_names")) {
    list(code = code, ref_code = NA_character_, source = "column_names",
         provenance = "Named from the words its column names begin with: what the items measure, NOT a recognised instrument, and not checked against the paper.")
  } else if (identical(src, "unnamed_block") || is.na(scale) || !nzchar(scale)) {
    list(code = code, ref_code = NA_character_, source = "unnamed_block",
         provenance = "A set of columns detected in the data as the items of one scale, but NOT named: neither a known instrument nor a construct metacheck could infer from the available text. Recorded for its structure (items + response scale) only.")
  } else {
    list(code = code, ref_code = ref_code, source = "manuscript",
         provenance = "A named instrument identified from the manuscript text but not present in the OpenScales registry.")
  }
}

# -- Reference instrument lookup (OpenScales item-level data) ------------------
# `scales` identifies an instrument by NAME; `scale_meta` / `scale_items` /
# `scale_scoring` (see data-raw/scale_items.R) describe what that instrument
# actually contains. These helpers join the two, so a scale detected in shared
# data can be compared against the published original: how many items it should
# have, which of them are reverse-keyed, and its reported reliability.
#
# The join path is scale NAME -> scales$code -> scale_meta$code. Only the ~200
# dictionary rows carrying an OpenScales code can resolve; curated additions
# (code == "") have no upstream definition and return NULL. That is a property
# of the dictionary, not of the item data.
#
# Lazily loaded and cached: the datasets live in the package, but a module may
# run against a partially-installed namespace, so every access is guarded.
# Read with metacheck:: (#844): a dataset is kept in the package's store of
# lazy data, not in its namespace, so get() found it only when metacheck was
# attached.
.scale_ref_data <- local({
  cached <- NULL
  function() {
    if (!is.null(cached)) return(cached)
    guard <- function(d) tryCatch(d, error = function(e) NULL)
    cached <<- list(meta    = guard(metacheck::scale_meta),
                    items   = guard(metacheck::scale_items),
                    scoring = guard(metacheck::scale_scoring))
    cached
  }
})

# The OpenScales code for a scale NAME, or NA when the name is not a dictionary
# instrument or the dictionary row carries no code (a curated addition).
.scale_ref_code <- function(scale, dict) {
  if (is.null(scale) || length(scale) != 1L || is.na(scale) || !nzchar(scale))
    return(NA_character_)
  i <- which(.scale_name_keys_of(dict$name) == .scale_name_key(scale))
  if (!length(i)) return(NA_character_)
  code <- dict$code[i[1]]
  if (is.na(code) || !nzchar(code)) return(NA_character_)
  ref <- .scale_ref_data()$meta
  if (is.null(ref) || !(code %in% ref$code)) return(NA_character_)
  code
}

# Everything known upstream about instrument `code`: the registry record plus
# its items and subscales. NULL when the code has no reference definition.
.scale_reference <- function(code) {
  if (is.null(code) || length(code) != 1L || is.na(code) || !nzchar(code))
    return(NULL)
  d <- .scale_ref_data()
  if (is.null(d$meta) || is.null(d$items)) return(NULL)
  m <- d$meta[d$meta$code == code, , drop = FALSE]
  if (!nrow(m)) return(NULL)
  items <- d$items[d$items$code == code, , drop = FALSE]
  if (!nrow(items)) return(NULL)
  scoring <- if (!is.null(d$scoring))
    d$scoring[d$scoring$code == code, , drop = FALSE] else NULL
  list(meta = m[1, , drop = FALSE], items = items, scoring = scoring)
}

# Normalised item wording for comparison: lowercase, punctuation and HTML
# stripped, whitespace collapsed. Item text is copied between codebooks with
# cosmetic drift ("I don't like crowds" / "I do not like crowds."), so an exact
# string test under-matches badly.
.item_text_key <- function(x) {
  x <- gsub("<[^>]*>", " ", x %||% "")            # codebook labels carry markup
  x <- tolower(x)
  x <- gsub("n't\\b", " not", x)                  # don't -> do not
  x <- gsub("[^a-z0-9]+", " ", x)
  trimws(gsub("\\s+", " ", x))
}

# Match a detected block's item wording against a reference instrument.
#
# `wording` is a named character vector: column name -> codebook item text.
# Returns one row per detected column with the reference item it matched (by
# normalised wording) and that item's `reverse` flag, or NULL when the block has
# no usable wording at all.
#
# DELIBERATELY exact-on-normalised-text, not fuzzy: a wrong item->item link
# would attach a wrong reverse flag, which is worse than no flag. Columns that
# do not match a reference item come back with reverse = NA (unknown), never
# FALSE -- absence of a match is not evidence the item is forward-keyed.
.scale_match_items <- function(wording, reference) {
  if (is.null(reference) || is.null(wording) || !length(wording)) return(NULL)
  wording <- wording[!is.na(wording) & nzchar(wording)]
  if (!length(wording)) return(NULL)

  ref_key <- .item_text_key(reference$items$text)
  # Ambiguous wording (the same text twice in one instrument) cannot identify an
  # item, so it is dropped rather than guessed at.
  dup <- duplicated(ref_key) | duplicated(ref_key, fromLast = TRUE)
  ref_key[dup] <- NA_character_

  i <- match(.item_text_key(wording), ref_key)
  data.frame(
    column_name  = names(wording),
    ref_item_id  = reference$items$item_id[i],
    ref_text     = reference$items$text[i],
    ref_reverse  = reference$items$reverse[i],
    ref_dimension = reference$items$dimension[i]
  )
}

# -- Value labels / code lists + missing-value scheme (DDI ValueDomain) ---------
# A categorical variable's meaning lives in its code list -- the mapping
# 1="Strongly disagree" ... 5="Strongly agree" -- and in which codes denote
# missingness (-99="refused"). DDI models these as CodeList / ValueDomain and
# MissingValues. We serialise a code list as a compact JSON object keyed by code
# ("{\"1\":\"Male\",\"2\":\"Female\"}") so it survives as a single data.frame
# column and round-trips through the label-matching machinery unchanged.

# Encode a named code->label mapping as a JSON string. `codes` are the values,
# `labels` the human labels (same length). Returns NA when empty.
.encode_value_labels <- function(codes, labels) {
  keep <- !is.na(codes) & !is.na(labels) & nzchar(trimws(as.character(labels)))
  if (!any(keep)) return(NA_character_)
  obj <- as.list(as.character(labels[keep]))
  names(obj) <- as.character(codes[keep])
  tryCatch(as.character(jsonlite::toJSON(obj, auto_unbox = TRUE)),
           error = function(e) NA_character_)
}

# Decode a value-labels JSON string back to a named character vector
# (names = codes, values = labels). Returns NULL on failure / NA.
.decode_value_labels <- function(s) {
  if (is.null(s) || length(s) != 1 || is.na(s) || !nzchar(s)) return(NULL)
  out <- tryCatch(jsonlite::fromJSON(s), error = function(e) NULL)
  if (is.null(out) || length(out) == 0) return(NULL)
  v <- unlist(out); v[!is.na(v)]
}

# Encode a set of missing-value codes (optionally with reasons) as JSON. `codes`
# is a vector of the sentinel codes; `reasons` an optional same-length vector of
# labels ("refused", "not applicable"). Returns NA when empty.
.encode_missing_values <- function(codes, reasons = NULL) {
  codes <- codes[!is.na(codes)]
  if (length(codes) == 0) return(NA_character_)
  if (is.null(reasons)) {
    tryCatch(as.character(jsonlite::toJSON(as.character(codes))),
             error = function(e) NA_character_)
  } else {
    .encode_value_labels(codes, reasons)
  }
}

# Regex identifying a value-label's TEXT as a missing-data sentinel (e.g.
# "Refused", "N/A", "Prefer not to answer") rather than a genuine substantive
# response category. Every alternative is \b-word-boundary-anchored: an
# earlier unanchored version matched "na"/"unknown" as bare substrings of
# ordinary words and text (e.g. "Argenti-NA", "Native Americans", "Other or
# Unknown" as a real ethnicity category), misclassifying whole country lists
# and Likert-scale anchor sets as missing-value schemes. The bare "unknown"
# alternative was dropped entirely -- a value literally labelled "Unknown" is
# usually a genuine "respondent didn't know their own [ethnicity/status/etc.]"
# response option, not evidence the field is unanswered, and no amount of
# anchoring makes that single word unambiguous. Shared by .haven_value_labels()
# (SPSS/Stata haven attributes) and .missing_from_value_labels() (codebook-text
# derived value labels) so both paths classify identically.
#
# "na"/"n/a" gets its OWN, stricter sub-pattern rather than joining the
# word-boundary alternation below: \b alone isn't enough, because "na" is a
# short, ordinary word in other languages (Polish "na" = "on/for"), so
# \bna\b still matches real prose like "na czym polega" ("what it involves")
# or "na co zasluguje" ("what [they] deserve") in a genuine, non-missing
# response option. Requiring the token to be the WHOLE label (bare "N/A",
# "n/a", "N/A.") or the LAST word after - or : ("ID12345 - N/A") keeps genuine
# abbreviation uses while excluding "na" embedded mid-sentence in running
# prose. "N/A (some reason)" is deliberately NOT matched -- a parenthetical
# reason after N/A means the researcher gave that code a substantive meaning
# ("N/A -- I live alone"), not a bare missingness sentinel, so it is not
# accepted as a valid missing-value declaration here.
.missing_na_re <- paste0(
  "(?i)^\\s*n/?a\\.?\\s*$|",
  "(?i)[-:]\\s*n/?a\\s*[.)]?\\s*$"
)

.missing_label_re <- paste0(
  "(?i)\\b(",
  "missing|",
  "refus(ed|al)?|",
  "declin(ed|e)?|",
  "no\\s*(answer|response|data)|",
  "did\\s*not\\s*respond|",
  "not\\s*(applicable|asked|reported|answered)|",
  "prefer\\s*not\\s*to\\s*(answer|say|respond)|",
  "don'?t\\s*know|",
  "skip(ped)?|",
  "unanswered|",
  "(left\\s*)?blank|",
  "withheld|",
  "system\\s*missing",
  ")\\b"
)

# Does a set of value-label TEXTS look like free-text survey responses rather
# than a controlled category vocabulary? A genuine codebook's category names --
# even a long one, like a 239-country pick-list or a detailed occupation
# taxonomy -- stay short, proper-noun-like phrases. JASP/jamovi auto-
# factorizes ANY nominal-text column (assigning one integer level per UNIQUE
# observed value, then storing that level->string map exactly like a haven
# `attr(,"labels")`), so an open-ended comments field arrives looking like a
# codebook whose "categories" are full sentences, participant IDs, and typos --
# label count alone can't distinguish the two cases (a real country list can
# be far larger than a small free-text field's unique-response count), but
# label LENGTH can: category names are short, free-text responses run long.
.looks_like_freetext_labels <- function(labs) {
  txt <- trimws(as.character(labs))
  # an NA label name is left out like an empty one: nzchar(NA) is TRUE and
  # nchar(NA) is NA, so the result was NA and the caller's && stopped (U60)
  txt <- txt[!is.na(txt) & nzchar(txt)]
  if (length(txt) < 5) return(FALSE)   # too few to judge reliably
  mean(nchar(txt) > 40) > 0.2          # a meaningful fraction are long prose
}

# Extract value labels + declared missing values from one haven column. Returns
# list(value_labels = <json|NA>, missing_values = <json|NA>). haven puts the
# code list in attr(,"labels") and SPSS-declared missings in attr(,"na_values")
# / attr(,"na_range"); a labelled code whose label names it missing (e.g.
# "Refused", "N/A") is also treated as a missing code.
.haven_value_labels <- function(col) {
  labs <- attr(col, "labels")
  na_values <- attr(col, "na_values")
  na_range  <- attr(col, "na_range")
  vl <- NA_character_
  miss_codes <- numeric(0); miss_reasons <- character(0)

  # A JASP/omv free-text column factorized to one level per unique value: skip
  # entirely rather than encode it as a bogus "codebook" (see
  # .looks_like_freetext_labels() above) -- checked on the LABEL TEXT, not the
  # label COUNT, since a real codebook (a country pick-list) can legitimately
  # have far more entries than a small free-text field has unique responses.
  if (!is.null(labs) && length(labs) > 0 && .looks_like_freetext_labels(names(labs)))
    labs <- NULL

  if (!is.null(labs) && length(labs) > 0) {
    codes  <- unname(labs)
    reasons <- names(labs)
    vl <- .encode_value_labels(codes, reasons)
    # Labels that read as missingness -> sentinel missing codes.
    is_miss <- grepl(.missing_label_re, reasons, perl = TRUE) |
               grepl(.missing_na_re, reasons, perl = TRUE)
    if (any(is_miss)) {
      miss_codes  <- c(miss_codes, codes[is_miss])
      miss_reasons <- c(miss_reasons, reasons[is_miss])
    }
  }
  if (!is.null(na_values)) {
    miss_codes  <- c(miss_codes, na_values)
    miss_reasons <- c(miss_reasons, rep(NA_character_, length(na_values)))
  }
  if (!is.null(na_range) && length(na_range) == 2 && all(is.finite(na_range))) {
    # A declared missing RANGE: record its endpoints as a compact note.
    miss_codes  <- c(miss_codes, na_range)
    miss_reasons <- c(miss_reasons, rep("range", 2))
  }
  mv <- if (length(miss_codes) > 0) {
    keep <- !duplicated(miss_codes)
    r <- miss_reasons[keep]
    if (all(is.na(r))) .encode_missing_values(miss_codes[keep])
    else .encode_value_labels(miss_codes[keep], r)
  } else NA_character_

  list(value_labels = vl %||% NA_character_, missing_values = mv %||% NA_character_)
}

# Is this string a bare number? Used to find the CODE side of a value-label pair.
.vl_is_numeric <- function(x) grepl("^-?\\d+(\\.\\d+)?$", trimws(x))

# Split a codebook "values" cell into raw left/right halves of each entry.
# Direction is NOT decided here -- see .parse_value_label_text().
.vl_split_pairs <- function(s) {
  # Scale ANCHORS written as "1 (very negative) to 7 (very positive)" -- by far
  # the most common way authors label only the two ends of a rating scale, and
  # the joiner is a word ("to") or a dash rather than a list separator, so the
  # generic entry-splitting below cannot reach it. Handled first, and only when
  # EVERY parenthesised group is preceded by a number, so ordinary prose that
  # merely contains brackets is not mistaken for a code list.
  anchors <- regmatches(s, gregexpr(
    "(-?\\d+(?:\\.\\d+)?)\\s*\\(([^)]{1,60})\\)", s, perl = TRUE))[[1]]
  if (length(anchors) >= 2) {
    am <- regmatches(anchors, regexec(
      "^(-?\\d+(?:\\.\\d+)?)\\s*\\(([^)]{1,60})\\)$", anchors, perl = TRUE))
    good <- lengths(am) == 3
    if (sum(good) >= 2) {
      return(list(lhs = vapply(am[good], `[`, character(1), 2L),
                  rhs = trimws(vapply(am[good], `[`, character(1), 3L))))
    }
  }

  # Entries separate on ; | newline. A comma also separates, but only when the
  # next entry starts with a code -- checked for BOTH directions, since a comma
  # inside a label ("Counselors, Social workers=21") must not split.
  parts <- unlist(strsplit(
    s,
    paste0("\\s*[;|\\n]\\s*",
           "|\\s*,\\s*(?=\\s*-?\\d+(\\.\\d+)?\\s*[:=])",
           "|\\s*,\\s*(?=[^,;|=:]{1,40}[:=]\\s*-?\\d+(\\.\\d+)?\\s*(,|;|\\||$))"),
    perl = TRUE))
  parts <- trimws(parts[nzchar(trimws(parts))])
  if (!length(parts)) return(NULL)
  m <- regmatches(parts, regexec("^\\s*(.+?)\\s*[:=]\\s*(.+?)\\s*$", parts, perl = TRUE))
  ok <- lengths(m) == 3
  if (!any(ok)) {
    # No ":"/"=" anywhere. Authors also write "1-Male", "1. Male", "1) Male"
    # and "1 Male" -- the same convention .extract_codebook_positional() already
    # accepts for anchor columns. Only a NUMERIC code is allowed here: with text
    # on both sides ("High vs. Low") there is no separator to mark the split, so
    # such a string is prose, not a code list. A bare "1,2,3" has no labels at
    # all and is correctly left unparsed by the >=2-pairs rule below.
    m <- regmatches(parts, regexec(
      "^\\s*(-?\\d+(?:\\.\\d+)?)\\s*(?:[-\u2013\u2014).]\\s*|\\s+)([A-Za-z].*?)\\s*$",
      parts, perl = TRUE))
    ok <- lengths(m) == 3
    if (!any(ok)) return(NULL)
  }
  list(lhs = vapply(m[ok], `[`, character(1), 2L),
       rhs = vapply(m[ok], `[`, character(1), 3L))
}

# Parse a codebook "values" cell into value labels. Handles the textual encodings
# authors actually use, in EITHER direction:
#   "1 = Male; 2 = Female"      (code = label)
#   "Male = 1; Female = 2"      (label = code)  <- more common in practice
#   "M = Male; F = Female"      (text = text)   <- needs `observed` to resolve
#
# Direction is decided ONCE PER CELL, never per pair: a cell that mixes
# "1=Male" with "Female=2" would otherwise produce a scrambled mapping. The
# numeric side is the code whenever exactly one side is consistently numeric.
#
# When NEITHER side is numeric the string alone is ambiguous -- "M = Male" and
# "Male = M" are structurally identical. `observed` (a sample of the actual data
# column's values, e.g. data_check's `sample_values`) resolves it: whichever side
# matches what is really stored in the column is the code. Without `observed`
# such a cell is left unparsed rather than guessed, since inventing a direction
# would silently invert every label for that variable.
#
# Returns a value-labels JSON string or NA.
.parse_value_label_text <- function(s, observed = NULL) {
  if (is.null(s) || is.na(s) || !nzchar(trimws(s))) return(NA_character_)
  pr <- .vl_split_pairs(as.character(s))
  if (is.null(pr) || length(pr$lhs) < 2) return(NA_character_)  # need a real mapping

  l_num <- mean(.vl_is_numeric(pr$lhs))
  r_num <- mean(.vl_is_numeric(pr$rhs))
  codes <- NULL; labels <- NULL
  if (l_num >= 0.8 && r_num < 0.8) {
    codes <- pr$lhs; labels <- pr$rhs
  } else if (r_num >= 0.8 && l_num < 0.8) {
    codes <- pr$rhs; labels <- pr$lhs
  } else if (!is.null(observed) && length(observed)) {
    ov <- unique(trimws(as.character(observed)))
    ov <- ov[!is.na(ov) & nzchar(ov)]
    hit_l <- mean(trimws(pr$lhs) %in% ov)
    hit_r <- mean(trimws(pr$rhs) %in% ov)
    if (hit_l > hit_r) { codes <- pr$lhs; labels <- pr$rhs }
    else if (hit_r > hit_l) { codes <- pr$rhs; labels <- pr$lhs }
  }
  if (is.null(codes)) return(NA_character_)
  .encode_value_labels(codes, labels)
}

# From a value-labels JSON string, derive the missing-value scheme: the codes
# whose label reads as missingness ("refused", "n/a", "prefer not to answer").
# Returns a missing-values JSON string or NA. Used so a code list from a text
# codebook contributes to the missing scheme, matching the haven path.
.missing_from_value_labels <- function(vl_json) {
  vl <- .decode_value_labels(vl_json)
  if (is.null(vl) || length(vl) == 0) return(NA_character_)
  is_miss <- grepl(.missing_label_re, unname(vl), perl = TRUE) |
             grepl(.missing_na_re, unname(vl), perl = TRUE)
  if (!any(is_miss)) return(NA_character_)
  .encode_value_labels(names(vl)[is_miss], unname(vl)[is_miss])
}

# Find a dedicated "missing values" column. Kept separate from the value-label
# finder because missingness is its OWN field: a codebook may declare sentinel
# codes ("-9 = not answered") without listing any ordinary value labels, and
# folding the two together would record a missing code as a real category.
.find_missing_value_col <- function(col_names) {
  # "assigned missing values" is the wording in Lewis's template and in
  # datamgmtinedresearch.com Table 8.1, both of which list it as a REQUIRED
  # data-dictionary field.
  re <- paste0("^((assigned|declared|defined) )?(missing|missings|",
               "missing values?|missing codes?|missing data|",
               "na values?|na codes?|missing value codes?)$")
  col_names[grepl(re, .normalize_header(col_names), perl = TRUE)][1]
}

# Find a "value labels" / "coding" column in a structured codebook's headers.
.find_value_label_col <- function(col_names) {
  # Separator-insensitive like .find_codebook_cols(). "code"/"codes" are NOT
  # here: they name the VARIABLE column in real codebooks (an item's code), and
  # a word must belong to exactly one role.
  # "variable levels", "allowed values" and "possible values" were each found in
  # the corpus naming a code list that no pattern matched.
  #
  # "missing values" is deliberately NOT here, even though it appears in real
  # codebooks: missingness is a SEPARATE field (`missing_values`), derived from
  # value labels whose text reads as missingness. Accepting it as a value-label
  # header means that in a codebook with no values column it would be chosen as
  # THE code list, so "-99 = Refused" would be recorded as an ordinary value
  # label rather than a missing code -- a silent semantic error.
  #
  # "response options (see second sheet)" is likewise NOT accepted: the codes
  # live elsewhere, so the cell holds a cross-reference rather than a mapping.
  # "allowable values" is the wording used by Crystal Lewis's widely-shared
  # data-dictionary template and by datamgmtinedresearch.com Table 8.1, which
  # both list it as a REQUIRED field ("allowable values/range, including labels
  # associated with categorical codes").
  re <- paste0("^(value labels?|values?|coding|categor(y|ies)|",
               "response options?|response codes?|levels?|value meanings?|",
               "valid values|value codes?|answers|",
               "variable levels|allowe?d values|allowable values|",
               "possible values|permitted values)$")
  col_names[grepl(re, .normalize_header(col_names), perl = TRUE)][1]
}

# Find a "question text" column in a codebook.
.find_question_col <- function(col_names) {
  # "question in survey" / "question wording" / "question translated" all occur
  # in the corpus, so a trailing qualifier is allowed after "question".
  re <- paste0("^(question|questions|question text|question wording|",
               "question in survey|item text|item wording|prompt|",
               "survey question|item description)$")
  col_names[grepl(re, .normalize_header(col_names), perl = TRUE)][1]
}
# Find a "coding instructions" column: how this variable's values came about.
#
# DDI models this two ways -- `codingInstructions` (with `typeOfCodingInstruction`,
# an OPEN conceptType with no fixed vocabulary) for processing rules, and
# `var/derivation` (`drvdesc` prose + `drvcmd` syntax) for a variable computed
# from others. Crystal Lewis's template calls the column `transformations`
# ("Recodings or calculations"), and datamgmtinedresearch.com Table 8.1 lists
# "Transformations" as a REQUIRED data-dictionary field.
#
# This is the single most useful optional field because it answers "where did
# this number come from?" -- covering scale scores ("mean of items 1-10"),
# reverse scoring ("6 - bds_3"), exclusions, and transformations in one place.
# It is also the only home DDI offers for REVERSE KEYING: no standard checked
# (DDI-Codebook 2.6, DDI Lifecycle, Psych-DS) has a reverse/polarity element,
# and DDI's own schema example uses `<typeOfCodingInstruction>recode</...>`.
#
# Stored as free text and deliberately NOT parsed: `typeOfCodingInstruction` is
# an open vocabulary, so there is no canonical wording to match against.
# "scoring" is here and not among the value-label columns: it says how a
# score is computed, not what a value means, and being in both lists the same
# cell was stored twice (DC-16).
.find_coding_instruction_col <- function(col_names) {
  re <- paste0("^(coding instructions?|coding instruction|instructions?|",
               "transformations?|recodings?|recoding|calculations?|",
               "calculation recoding|derivations?|derived|derivation description|",
               "computations?|computed|how computed|scoring|scoring instructions?)$")
  col_names[grepl(re, .normalize_header(col_names), perl = TRUE)][1]
}

# Extract variable-label pairs from a structured data.frame (CSV/Excel rows).
# Returns NULL when no matching header columns are found.
# Does a character vector look like variable NAMES (short, no spaces, mostly
# alnum/underscore -- neo1, BFI_3, q07)? Used by the positional layout detector.
.looks_like_varnames <- function(x) {
  x <- trimws(as.character(x)); x <- x[nzchar(x) & !is.na(x)]
  if (length(x) < 3) return(FALSE)
  ok <- grepl("^[A-Za-z][A-Za-z0-9_.]{0,30}$", x) & !grepl("\\s", x)
  mean(ok) >= 0.8 && length(unique(x)) >= 0.8 * length(x)   # mostly ids, mostly unique
}

# Does a character vector look like item WORDING (sentence-like: has spaces, some
# length, not all identical)?
.looks_like_wording <- function(x) {
  x <- trimws(as.character(x)); x <- x[nzchar(x) & !is.na(x)]
  if (length(x) < 3) return(FALSE)
  mean(grepl("\\s", x)) >= 0.6 && stats::median(nchar(x)) >= 8
}

# Positional codebook extractor for sheets/files with NO usable header row (a
# prose title instead of column names, e.g. an IPIP-NEO sheet whose columns are
# item-id | wording | anchor1 | anchor2 | ...). Scans for a column that looks
# like variable names with an adjacent column that looks like item wording; any
# further columns whose values look like "1 - Label" anchors are gathered into a
# value-labels code list. Returns a codebook-vars data.frame or NULL.
.extract_codebook_positional <- function(df, src) {
  if (is.null(df) || nrow(df) < 3 || ncol(df) < 2) return(NULL)
  raw <- as.data.frame(lapply(df, as.character), stringsAsFactors = FALSE)
  p <- ncol(raw)

  var_j <- NA_integer_; lab_j <- NA_integer_
  for (j in seq_len(p - 1L)) {
    if (.looks_like_varnames(raw[[j]]) && .looks_like_wording(raw[[j + 1L]])) {
      var_j <- j; lab_j <- j + 1L; break
    }
  }
  if (is.na(var_j)) return(NULL)

  keep <- nzchar(trimws(raw[[var_j]])) & !is.na(raw[[var_j]])
  rows <- raw[keep, , drop = FALSE]
  if (nrow(rows) < 3) return(NULL)

  # Anchor columns: columns after the label whose cells look like "N - Label".
  anchor_js <- integer(0)
  for (j in seq.int(lab_j + 1L, p)) {
    if (j > p) break
    vals <- trimws(rows[[j]]); vals <- vals[nzchar(vals) & !is.na(vals)]
    if (length(vals) && mean(grepl("^[0-9]+\\s*[-=:.)]", vals)) >= 0.6)
      anchor_js <- c(anchor_js, j)
  }
  value_labels <- rep(NA_character_, nrow(rows))
  if (length(anchor_js)) {
    # A scale block shares one anchor set; build it once from the first data row
    # that has anchors, as JSON {code: label}.
    for (i in seq_len(nrow(rows))) {
      cells <- trimws(as.character(rows[i, anchor_js]))
      cells <- cells[nzchar(cells) & !is.na(cells)]
      m <- regmatches(cells, regexec("^([0-9]+)\\s*[-=:.)]\\s*(.+)$", cells))
      codes <- vapply(m, function(z) if (length(z) == 3) z[2] else NA_character_, character(1))
      labs  <- vapply(m, function(z) if (length(z) == 3) trimws(z[3]) else NA_character_, character(1))
      ok <- !is.na(codes)
      if (any(ok))
        value_labels[i] <- .encode_value_labels(codes[ok], labs[ok])
    }
  }

  data.frame(
    codebook_variable = trimws(rows[[var_j]]),
    label             = trimws(rows[[lab_j]]),
    codebook_source   = src,
    group             = NA_character_,
    value_labels      = value_labels,
    missing_values    = vapply(value_labels, .missing_from_value_labels,
                               character(1), USE.NAMES = FALSE),
    question          = NA_character_,
    coding_instructions = NA_character_
  )
}

# Parse a GitHub-flavoured markdown table into a codebook. A README that carries
# its data dictionary as a pipe table is a real convention -- TidyTuesday ships
# every dataset this way ("|variable |class |description |") -- and the table is
# fully structured, so it should never reach the LLM. Scans for a separator rule
# ("|---|---|") whose preceding row is a codebook header, then reads rows until
# the table ends. Returns a codebook-vars data.frame or NULL.
.extract_markdown_codebook <- function(path, src, observed = list()) {
  ln <- tryCatch(.utf8_lines(readLines(path, warn = FALSE)), error = function(e) NULL)
  if (is.null(ln) || !length(ln)) return(NULL)
  ln <- iconv(ln, to = "UTF-8", sub = "")
  ln[is.na(ln)] <- ""
  rule_re <- "^[[:space:]]*[|][[:space:]:-]*[-][[:space:]:|-]*$"
  rules <- grep(rule_re, ln)
  rules <- rules[rules > 1L]
  if (!length(rules)) return(NULL)

  cells <- function(x) {
    x <- sub("^[[:space:]]*[|]", "", x)
    x <- sub("[|][[:space:]]*$", "", x)
    trimws(unlist(strsplit(x, "[|]", fixed = FALSE)))
  }
  out <- list()
  for (i in rules) {
    hdr <- cells(ln[i - 1L])
    hdr <- hdr[nzchar(hdr)]
    if (length(hdr) < 2L || is.null(.find_codebook_cols(hdr))) next
    body <- list()
    j <- i + 1L
    while (j <= length(ln) && grepl("[|]", ln[j])) {
      rw <- cells(ln[j])
      if (any(nzchar(rw))) {
        length(rw) <- length(hdr)          # pad/truncate to the header width
        body[[length(body) + 1L]] <- rw
      }
      j <- j + 1L
    }
    if (!length(body)) next
    df <- as.data.frame(do.call(rbind, body), stringsAsFactors = FALSE)
    names(df) <- hdr
    df[] <- lapply(df, function(z) { z[is.na(z)] <- ""; z })
    one <- .extract_structured_codebook(df, src, observed)
    if (!is.null(one) && nrow(one) > 0) out[[length(out) + 1L]] <- one
  }
  if (!length(out)) return(NULL)
  dplyr::bind_rows(out)
}

# First non-empty scalar among a set of candidate field names, case-insensitively.
.json_field <- function(entry, names_want) {
  nm <- names(entry)
  if (is.null(nm)) return(NA_character_)
  for (w in names_want) {
    j <- which(tolower(nm) == w)
    if (!length(j)) next
    v <- entry[[j[1]]]
    if (is.null(v) || length(v) != 1 || is.list(v)) next
    v <- trimws(as.character(v))
    if (!is.na(v) && nzchar(v)) return(v)
  }
  NA_character_
}

# Encode a JSON codebook's value-label field. Real files use several shapes:
#   [{"name": "1", "label": "Male"}, ...]   (name = code, label = meaning)
#   {"1": "Male", "2": "Female"}            (plain object)
#   ["1 = Male", "2 = Female"]              (strings)
# In the corpus the per-entry `label` is FREQUENTLY EMPTY and the meaning lives
# in `name` ("ja"/"nein"), so an empty label falls back to using `name` as its
# own label rather than dropping the pair.
.json_value_labels <- function(vl) {
  if (is.null(vl) || length(vl) == 0) return(NA_character_)
  if (is.list(vl) && !is.null(names(vl)) && !any(vapply(vl, is.list, logical(1)))) {
    return(.encode_value_labels(names(vl), unlist(vl, use.names = FALSE)))
  }
  codes <- character(0); labs <- character(0)
  for (v in vl) {
    if (is.list(v)) {
      cd <- .json_field(v, c("name", "value", "code", "level"))
      lb <- .json_field(v, c("label", "meaning", "text"))
      if (is.na(cd)) next
      codes <- c(codes, cd)
      labs  <- c(labs, if (is.na(lb)) cd else lb)   # empty label -> code names itself
    } else if (length(v) == 1 && !is.na(v)) {
      pr <- .vl_split_pairs(as.character(v))
      if (!is.null(pr) && length(pr$lhs)) { codes <- c(codes, pr$lhs); labs <- c(labs, pr$rhs) }
    }
  }
  if (length(codes) < 1) return(NA_character_)
  .encode_value_labels(codes, labs)
}

# Parse a JSON codebook: an array of per-variable objects, or an object wrapping
# one under a key such as "variables" / "variableMeasured" (schema.org, as the
# `codebook` R package and Psych-DS emit). Field names are matched leniently
# because no single convention dominates. Returns a codebook-vars data.frame or
# NULL when the file is not a per-variable codebook.
.extract_json_codebook <- function(path, src) {
  j <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE),
                error = function(e) NULL)
  if (is.null(j)) return(NULL)
  # Unwrap a container object; schema.org puts the list under variableMeasured.
  if (is.list(j) && !is.null(names(j))) {
    for (k in c("variableMeasured", "variables", "columns", "fields",
                "codebook", "items")) {
      hit <- which(tolower(names(j)) == tolower(k))
      if (length(hit) && is.list(j[[hit[1]]])) { j <- j[[hit[1]]]; break }
    }
  }
  if (!is.list(j) || length(j) == 0) return(NULL)
  entries <- Filter(function(e) is.list(e) && !is.null(names(e)), j)
  if (length(entries) < 2) return(NULL)

  var <- vapply(entries, .json_field, character(1),
                c("name", "variable", "variable_name", "varname", "column", "id"))
  lab <- vapply(entries, .json_field, character(1),
                c("label", "description", "title", "variable_label", "definition"))
  itm <- vapply(entries, .json_field, character(1),
                c("item_text", "question", "question_text", "wording", "prompt"))
  # A label may be absent while the item wording carries the meaning.
  lab <- ifelse(is.na(lab) & !is.na(itm), itm, lab)
  keep <- !is.na(var) & nzchar(var) & !is.na(lab) & nzchar(lab)
  if (sum(keep) < 2) return(NULL)

  vl <- vapply(entries, function(e) {
    f <- names(e)[tolower(names(e)) %in% c("value_label", "value_labels",
                                           "values", "levels", "categories")]
    if (!length(f)) return(NA_character_)
    .json_value_labels(e[[f[1]]])
  }, character(1))

  data.frame(
    codebook_variable = var[keep],
    label             = lab[keep],
    codebook_source   = src,
    group             = NA_character_,
    value_labels      = vl[keep],
    missing_values    = vapply(vl[keep], .missing_from_value_labels,
                               character(1), USE.NAMES = FALSE),
    question          = itm[keep],
    coding_instructions = NA_character_
  )
}

# Parse a multi-sheet spreadsheet codebook, format-agnostically.
#
# Excel (.xlsx/.xls, via readxl) and OpenDocument (.ods, via readODS) codebooks
# are structurally identical -- several sheets, a header row, one variable per
# row -- so all of the logic lives here and only the READER differs. `sheets()`
# returns sheet names; `read(sheet, header)` returns one sheet as a data.frame,
# with `header = FALSE` giving the un-headered grid.
#
# Every sheet is explored, not just the first: a codebook often keeps its scale
# item lists on separate tabs (an IPIP-NEO sheet beside a general "Codebook"
# sheet). Per sheet: try the named-header parser, then a header-row lookahead
# for sheets whose first row is a prose title ("Codebook for Studies 1-4",
# "NOTES") which pushes the real header down, then a positional fallback.
# Results are combined and `src` records the sheet so a variable can be traced.
.extract_spreadsheet_codebook <- function(sheets, read, src, observed,
                                          header_lookahead, only = NULL) {
  sh_names <- tryCatch(sheets(), error = function(e) character(0))
  # only the sheets asked for (parse_codebook()'s `sheets`)
  if (!is.null(only)) {
    sh_names <- intersect(sh_names, only)
    if (!length(sh_names)) return(NULL)
  }
  if (length(sh_names) == 0) sh_names <- NA_character_   # single default read
  parsed <- list()
  for (sh in sh_names) {
    df <- tryCatch(read(sh, TRUE), error = function(e) NULL)
    if (is.null(df)) next
    ssrc <- if (is.na(sh)) src else paste0(src, " [", sh, "]")
    one <- .extract_structured_codebook(df, ssrc, observed)
    if (is.null(one)) {
      hdrless <- tryCatch(read(sh, FALSE), error = function(e) NULL)
      if (!is.null(hdrless) && nrow(hdrless) > 1) {
        for (k in seq_len(min(nrow(hdrless) - 1L, header_lookahead))) {
          hdr <- trimws(as.character(unlist(hdrless[k, ])))
          if (is.null(.find_codebook_cols(hdr))) next
          sub <- hdrless[seq(k + 1L, nrow(hdrless)), , drop = FALSE]
          names(sub) <- hdr
          rownames(sub) <- NULL
          one <- .extract_structured_codebook(sub, ssrc, observed)
          if (!is.null(one)) break
        }
      }
    }
    if (is.null(one)) one <- .extract_codebook_positional(df, ssrc)
    if (!is.null(one) && nrow(one) > 0) parsed[[length(parsed) + 1L]] <- one
  }
  if (length(parsed) > 0) dplyr::bind_rows(parsed) else NULL
}

.extract_structured_codebook <- function(df, src, observed = list()) {
  if (is.null(df) || nrow(df) == 0 || ncol(df) < 2) return(NULL)
  cols <- .find_codebook_cols(names(df))
  if (is.null(cols)) return(NULL)
  # (an empty cell is NA when read from a spreadsheet, and nzchar(NA) is TRUE:
  # a blank row became a variable named NA)
  var_name <- trimws(as.character(df[[cols$var_col]]))
  rows <- df[!is.na(var_name) & nzchar(var_name), , drop = FALSE]
  if (nrow(rows) == 0) return(NULL)
  # Drop a CONTENT-FREE repeat: a variable name that already appeared in an
  # earlier row, restated here with a blank label. Some codebook exports
  # duplicate their whole variable list many times over with the label column
  # stripped on every repeat after the first (seen on a corrupted OSF
  # README_VariableLegend.csv: ~65 real rows followed by ~1,000,000 blank rows,
  # among which the same ~65 names recur every ~16,384 rows with an empty
  # label) -- inflating a real handful of variables into thousands of rows that
  # add nothing, all the way through matching and any LLM tier downstream.
  # Keeps the FIRST occurrence of every name regardless of its label (so a
  # codebook that is genuinely sparse -- one row per variable, sometimes with no
  # description at all -- is untouched), and keeps any row whose label is
  # non-blank even when the name repeats (so real per-group restatements, e.g.
  # the same variable documented again under a second study heading with its
  # own real description, survive).
  name_key <- trimws(as.character(rows[[cols$var_col]]))
  lab_blank <- !nzchar(trimws(as.character(rows[[cols$lab_col]])))
  rows <- rows[!(duplicated(name_key) & lab_blank), , drop = FALSE]
  if (nrow(rows) == 0) return(NULL)

  # Optional DDI-derived columns: value labels / coding, question text,
  # Each is parsed per row when its column is present.
  val_col <- .find_value_label_col(names(df))
  q_col   <- .find_question_col(names(df))
  ci_col  <- .find_coding_instruction_col(names(df))
  na_str  <- function(x) { x <- trimws(as.character(x)); ifelse(nzchar(x), x, NA_character_) }

  # `observed` maps a variable name -> a sample of that column's real values, so
  # a text-coded cell ("M = Male") can be resolved against the data instead of
  # guessed. Absent (the usual case here, since a codebook file is parsed before
  # any data is read), such cells stay unparsed.
  value_labels <- if (!is.na(val_col)) {
    vn <- trimws(as.character(rows[[cols$var_col]]))
    vapply(seq_len(nrow(rows)), function(i) {
      .parse_value_label_text(as.character(rows[[val_col]])[i], observed[[vn[i]]])
    }, character(1))
  } else rep(NA_character_, nrow(rows))
  # Missing scheme: any code whose LABEL reads as missingness ("99 = Refused"),
  # plus a dedicated missing-values column when the codebook declares one
  # ("-9 = not answered"). The explicit column wins where both are present,
  # since it states the author's intent rather than inferring it from wording.
  missing_values <- vapply(value_labels, .missing_from_value_labels,
                           character(1), USE.NAMES = FALSE)
  m_col <- .find_missing_value_col(names(df))
  if (!is.na(m_col)) {
    declared <- vapply(as.character(rows[[m_col]]), function(x) {
      if (is.na(x) || !nzchar(trimws(x))) return(NA_character_)
      # "-9 = not answered" -> a coded scheme; a bare "-9" -> codes only.
      pr <- .vl_split_pairs(x)
      if (!is.null(pr) && length(pr$lhs)) {
        num_l <- mean(.vl_is_numeric(pr$lhs))
        if (num_l >= 0.8) return(.encode_value_labels(pr$lhs, pr$rhs))
        if (mean(.vl_is_numeric(pr$rhs)) >= 0.8)
          return(.encode_value_labels(pr$rhs, pr$lhs))
      }
      codes <- trimws(unlist(strsplit(x, "\\s*[;,|]\\s*")))
      codes <- codes[nzchar(codes) & .vl_is_numeric(codes)]
      if (!length(codes)) return(NA_character_)
      .encode_missing_values(codes)
    }, character(1), USE.NAMES = FALSE)
    missing_values <- ifelse(is.na(declared), missing_values, declared)
  }

  data.frame(
    codebook_variable = as.character(rows[[cols$var_col]]),
    label             = as.character(rows[[cols$lab_col]]),
    codebook_source   = src,
    group             = NA_character_,
    value_labels      = value_labels,
    missing_values    = missing_values,
    question          = if (!is.na(q_col)) na_str(rows[[q_col]]) else NA_character_,
    coding_instructions = if (!is.na(ci_col)) na_str(rows[[ci_col]]) else NA_character_
  )
}

# Extract embedded variable labels from a haven-read data.frame (SPSS/Stata/SAS).
# Returns NULL if no labelled columns found. Caller adds parse_method = "haven".
# `group` scopes these labels to the ONE study/file they were embedded in
# (data_check's structure_df$group for this file) -- passing NA_character_
# (the default) leaves them unscoped, which match_column_labels() then applies
# to every column of that name PAPER-WIDE regardless of source file. That is
# correct when a genuinely paper-wide label truly applies everywhere, but it
# also means one file's mislabelled/anomalous embedded label (e.g. a JASP
# free-text factorization the .looks_like_freetext_labels() guard missed)
# would otherwise leak onto unrelated files' same-named columns in a
# different study. Callers that know the file's group should pass it.
.extract_haven_labels <- function(df, src, group = NA_character_) {
  labels <- vapply(names(df), function(col) {
    # exact: attr(x, "label") partially matches "labels", so a column with
    # value labels but no variable label got its first code as label (U145)
    lbl <- attr(df[[col]], "label", exact = TRUE)
    if (is.null(lbl)) NA_character_ else trimws(as.character(lbl[1]))
  }, character(1))
  # Value labels + declared missing values are useful even for columns without a
  # variable label, so harvest them for every column and keep any column that has
  # EITHER a label or a code list.
  vlmv <- lapply(names(df), function(col) .haven_value_labels(df[[col]]))
  value_labels   <- vapply(vlmv, function(x) x$value_labels %||% NA_character_, character(1))
  missing_values <- vapply(vlmv, function(x) x$missing_values %||% NA_character_, character(1))

  keep <- (!is.na(labels) & nzchar(labels)) | !is.na(value_labels)
  if (!any(keep)) return(NULL)
  data.frame(
    codebook_variable = names(df)[keep],
    label             = labels[keep],
    codebook_source   = src,
    group             = group,
    value_labels      = value_labels[keep],
    missing_values    = missing_values[keep],
    question          = NA_character_,
    coding_instructions = NA_character_
  )
}

# Does a line look like a codebook DEFINITION -- a short leading identifier, a
# separator (colon, equals, tab, or a 2+ space column gap), then descriptive
# text? Used to decide whether a PDF is worth sending to the LLM at all.
.cb_is_definition_line <- function(x) {
  grepl("^[ ]{0,8}[A-Za-z_][A-Za-z0-9_.$#-]{0,40}[ ]*([:=]|[ ]{2,}|\t)[ ]*[^ ].{3,}$",
        x, perl = TRUE)
}

# Decide whether a PDF's text is worth sending to the LLM, and return it if so.
#
# A PDF is only processed when its FIRST `probe_pages` pages already contain at
# least `min_defs` definition-looking lines on some page. Rationale: an LLM call
# on a PDF is the most expensive route we have, and a document whose opening
# pages hold no variable definitions is overwhelmingly a narrative coding manual,
# a survey printout, or a 375-page institutional report -- not a codebook we can
# use. Refusing those outright is deliberate policy, not an approximation: we do
# not send a huge PDF anywhere on the chance something useful appears late.
#
# The test counts definition lines rather than measuring their PROPORTION. That
# distinction matters: PDF codebooks are frequently wrapped multi-column tables
# where one variable's row spans a dozen physical lines, only the first of which
# looks like a definition. A proportion-based threshold reads those continuation
# lines as noise and rejects exactly the value-label content that makes a PDF
# codebook worth reading; a count does not.
#
# Returns the file's non-blank lines when the gate passes, or character(0) when
# the PDF should be skipped.
.pdf_codebook_lines <- function(path, probe_pages = 5L, min_defs = 5L,
                                max_pages = 60L) {
  if (!requireNamespace("pdftools", quietly = TRUE)) return(character(0))
  pages <- tryCatch(pdftools::pdf_text(path), error = function(e) NULL)
  if (is.null(pages) || !length(pages)) return(character(0))

  # Hard page ceiling, checked BEFORE the content probe. A book-length PDF is
  # never worth sending: the two 375-page WVS reports and the 232-page GIPO
  # codebooks in the corpus would each cost 50-200 LLM calls. The probe alone
  # cannot catch them -- the WVS report's page 2 is a centred TITLE page whose
  # layout incidentally matches the definition pattern 6 times, which is over
  # the threshold, so it passed the content gate while being exactly the file
  # we least want to send.
  if (length(pages) > max_pages) return(character(0))

  # pdf_text() is a single LOCAL read -- the whole gate costs no API calls.
  probe <- utils::head(pages, probe_pages)
  n_def <- vapply(probe, function(t) {
    ln <- unlist(strsplit(t, "\n"))
    ln <- ln[nzchar(trimws(ln))]
    if (!length(ln)) return(0L)
    sum(.cb_is_definition_line(ln))
  }, integer(1))
  if (max(c(0L, n_def)) < min_defs) return(character(0))

  ln <- unlist(strsplit(paste(pages, collapse = "\n"), "\n"))
  ln[nzchar(trimws(ln))]
}

# Strip RTF control codes from a string, returning plain text.
.strip_rtf <- function(text) {
  # The text of an RTF document, line by line. It was flattened to one line
  # that began with the font table, without paragraph breaks or characters
  # written as escapes (U215). Hidden groups are dropped, \\par and \\line are
  # line breaks, \\'hh (Windows-1252) and \\uN characters are decoded, and
  # escaped braces and backslashes are kept as characters.
  text <- paste(text, collapse = "\n")
  # hidden groups: font/colour tables, stylesheet, info, pictures, \\* groups.
  # The braces are counted once for the whole text; before, the rest of the
  # text was split into characters again for every hidden group, and the text
  # was put together again for every escaped character (68 seconds for a
  # 190,000-character file).
  hidden <- "\\{\\\\(fonttbl|colortbl|stylesheet|info|pict|\\*)"
  repeat {
    starts <- gregexpr(hidden, text, perl = TRUE)[[1]]
    if (starts[1] < 0) break
    chars <- strsplit(text, "")[[1]]
    brace <- which(chars == "{" | chars == "}")
    opens <- chars[brace] == "{"
    # the closing brace of each opening brace, found in one pass
    close_of <- integer(length(brace)); stack <- integer(0); top <- 0L
    for (j in seq_along(brace)) {
      if (opens[j]) { top <- top + 1L; stack[top] <- j }
      else if (top > 0L) { close_of[stack[top]] <- brace[j]; top <- top - 1L }
    }
    keep <- rep(TRUE, length(chars))
    done_to <- 0L
    for (s in as.integer(starts)) {
      if (s <= done_to) next                    # inside a group already dropped
      end <- close_of[match(s, brace)]
      if (end == 0L) end <- length(chars)       # never closed: to the end
      keep[s:end] <- FALSE
      done_to <- end
    }
    text <- paste(chars[keep], collapse = "")
  }
  # protect escaped characters
  text <- gsub("\\\\\\\\", "\001", text)
  text <- gsub("\\\\\\{", "\002", text)
  text <- gsub("\\\\\\}", "\003", text)
  text <- gsub("\\\\(par|line)\\b ?", "\n", text, perl = TRUE)
  text <- gsub("\\\\tab\\b ?", "\t", text, perl = TRUE)
  # \\'hh: one Windows-1252 byte
  repeat {
    m <- gregexpr("\\\\'[0-9a-fA-F]{2}", text, perl = TRUE)
    if (m[[1]][1] < 0) break
    hex <- substring(regmatches(text, m)[[1]], 3, 4)
    u <- unique(hex)
    ch <- vapply(u, function(h) {
      z <- iconv(rawToChar(as.raw(strtoi(h, 16L))), "CP1252", "UTF-8")
      if (is.na(z)) "" else z
    }, character(1))
    regmatches(text, m) <- list(unname(ch[match(hex, u)]))
  }
  # \\uN with its one-character fallback (often "?")
  repeat {
    m <- gregexpr("\\\\u-?[0-9]+ ?.?", text, perl = TRUE)
    if (m[[1]][1] < 0) break
    tok <- regmatches(text, m)[[1]]
    num <- as.integer(sub("^\\\\u(-?[0-9]+).*", "\\1", tok))
    neg <- !is.na(num) & num < 0
    num[neg] <- num[neg] + 65536L
    ch <- vapply(num, function(k) if (is.na(k)) "" else intToUtf8(k), character(1))
    regmatches(text, m) <- list(ch)
  }
  text <- gsub("\\\\~", " ", text)                       # non-breaking space
  text <- gsub("\\\\[-_]", "", text)                     # optional hyphen
  text <- gsub("\\\\[a-zA-Z]+-?[0-9]* ?", "", text)      # other control words
  text <- gsub("\\\\.", "", text)                        # other control symbols
  text <- gsub("[{}]", "", text)
  text <- gsub("\001", "\\", text, fixed = TRUE)
  text <- gsub("\002", "{", text, fixed = TRUE)
  text <- gsub("\003", "}", text, fixed = TRUE)
  # "[ \t]" with a real tab: inside brackets "\\t" is a backslash and a "t"
  lines <- trimws(gsub("[ \t]+", " ", strsplit(text, "\n", fixed = TRUE)[[1]]))
  paste(lines[nzchar(lines)], collapse = "\n")
}

# Extract plain text from a rich-text codebook file (docx/rtf/odt; a PDF is
# read by .pdf_codebook_lines()). Returns "" on any failure or missing
# optional dependency.
.extract_rich_text <- function(path, ext) {
  tryCatch({
    switch(ext,
      docx = {
        if (!requireNamespace("officer", quietly = TRUE)) return("")
        doc  <- officer::read_docx(path)
        summ <- officer::docx_summary(doc)
        txt  <- as.character(summ$text)
        paste(txt[nzchar(trimws(txt))], collapse = "\n")
      },
      rtf = {
        .strip_rtf(paste(.utf8_lines(readLines(path, warn = FALSE)), collapse = "\n"))
      },
      odt = {
        tmp <- tempfile()
        on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
        dir.create(tmp)
        tryCatch({
          utils::unzip(path, files = "content.xml", exdir = tmp)
          xml_path <- file.path(tmp, "content.xml")
          if (!file.exists(xml_path)) return("")
          raw <- paste(readLines(xml_path, warn = FALSE), collapse = "\n")
          txt <- gsub("<[^>]+>", " ", raw)
          txt <- gsub("&amp;", "&", txt, fixed = TRUE)
          txt <- gsub("&lt;", "<", txt, fixed = TRUE)
          txt <- gsub("&gt;", ">", txt, fixed = TRUE)
          txt <- gsub("&apos;", "'", txt, fixed = TRUE)
          txt <- gsub("&quot;", '"', txt, fixed = TRUE)
          trimws(gsub("\\s+", " ", txt))
        }, error = function(e) "")
      },
      ""
    )
  }, error = function(e) "")
}

#' Parse a codebook file into variable definitions
#'
#' Rule-based codebook reader. Handles structured tables (CSV/TSV/Excel with a
#' variable-name column and a label column, including wide-format transposition
#' and multi-row header scanning), and embedded haven labels (SPSS/Stata). For
#' rich-text formats (docx/pdf/rtf/odt) it extracts plain text. Files that yield
#' no structured definitions return their raw text lines (character vector) so
#' the caller can route them to an LLM when `llm_use(TRUE)`.
#'
#' @param path path to a codebook/readme file
#' @param header_lookahead rows to scan for a header in multi-level CSVs
#' @param observed a named list that gives, for a variable name, a sample of
#'   the values of that column in the data, so that a value label written as
#'   text ("M = Male") can be told from its reverse ("Male = M"); empty (the
#'   default) leaves such cells unparsed
#' @param group the file's study/experiment group (data_check's
#'   `structure_df$group` for this file), scoping the definitions it yields to
#'   that ONE study. `NA_character_` (the default) leaves them unscoped, which
#'   `match_column_labels()` then applies to every same-named column
#'   PAPER-WIDE -- correct for a genuinely paper-wide codebook, but it also lets
#'   one study's codebook (e.g. a `condition` variable coded 1-4 in Study A)
#'   leak onto an unrelated same-named column in Study B (coded 1-6). Callers
#'   that know the file's group should pass it. Mirrors `.extract_haven_labels`'s
#'   `group` argument.
#' @param sheets for a spreadsheet, the names of the sheets to read; `NULL`
#'   (the default) reads every sheet. A codebook sheet inside a data
#'   spreadsheet is read alone (#651), as the other sheets hold data, which
#'   the positional fallback would turn into made-up definitions.
#'
#' @returns a data.frame of variable definitions (`codebook_variable`, `label`,
#'   `codebook_source`, `group`, `parse_method`); a character vector of text
#'   lines when only unstructured text is available; or `NULL` on failure.
#' @export
#' @keywords internal
#' @examples
#' parse_codebook(file.path(demofile("repo"), "documentation",
#'                           "stroop_data_codebook.csv"))
parse_codebook <- function(path, header_lookahead = 5L, observed = list(),
                           group = NA_character_, sheets = NULL) {
  if (!file.exists(path)) return(NULL)
  ext <- tolower(tools::file_ext(path))
  src <- basename(path)

  result <- tryCatch(
    switch(ext,
      json = {
        .extract_json_codebook(path, src)
      },
      md = , markdown = , rmd = , qmd = {
        # A pipe table in a README/vignette is fully structured; parse it rather
        # than sending the prose to the LLM. Falls through to raw lines when the
        # file has no codebook table.
        .extract_markdown_codebook(path, src, observed)
      },
      csv = , tsv = , dat = {
        # A JSON codebook is sometimes shipped with a .csv extension (both
        # codebook_rawdata.csv and .json in the corpus are byte-identical JSON).
        # Sniff the first non-blank character and route rather than handing a
        # perfectly structured file to the LLM as raw text.
        first <- tryCatch({
          h <- .utf8_lines(readLines(path, n = 5L, warn = FALSE))
          h <- trimws(h[nzchar(trimws(h))])
          if (length(h)) substr(h[1], 1, 1) else ""
        }, error = function(e) "")
        if (first %in% c("[", "{")) {
          jres <- .extract_json_codebook(path, src)
          if (!is.null(jres)) {
            jres$parse_method <- "structured"
            # this leaves the function before the group is set below, so it
            # is set here (the same file named .json got it, named .csv not)
            if ("group" %in% names(jres) && !is.na(group) && nzchar(group))
              jres$group <- group
            return(jres)
          }
        }
        sep <- if (ext == "tsv") "\t" else .sniff_delimiter(path)
        # A UTF-8 BOM (EF BB BF) must be declared, not repaired downstream. It is
        # valid UTF-8, so the invalid-encoding check below does NOT fire on it,
        # but the three bytes stay glued to the first header cell -- turning
        # "Name" into "Name", which no header pattern matches. Reading with
        # "UTF-8-BOM" strips it. (Before this, the BOM bytes made iconv() report
        # invalid input, triggering the latin1 re-read below, which re-encoded
        # them as the visible "i>?" and broke header detection outright: files
        # with an identical header parsed or failed purely on BOM presence.)
        enc <- {
          b <- tryCatch(readBin(path, "raw", 3L), error = function(e) raw(0))
          if (length(b) == 3L && b[1] == as.raw(0xef) &&
              b[2] == as.raw(0xbb) && b[3] == as.raw(0xbf)) "UTF-8-BOM" else ""
        }
        raw <- tryCatch(
          utils::read.delim(path, sep = sep, header = FALSE,
                            check.names = FALSE, fileEncoding = enc),
          error = function(e) NULL
        )
        if (is.null(raw) || nrow(raw) == 0) {
          NULL
        } else {
          has_invalid <- any(vapply(raw, function(col) {
            is.character(col) &&
              any(is.na(iconv(col, from = "UTF-8", to = "UTF-8")) & !is.na(col))  # U64
          }, logical(1)))
          if (has_invalid) {
            raw <- tryCatch(
              utils::read.delim(path, sep = sep, header = FALSE,
                                check.names = FALSE, fileEncoding = "latin1"),
              error = function(e) NULL
            )
          }
          if (is.null(raw) || nrow(raw) == 0) {
            NULL
          } else {
            # Wide-format detection: variables as columns, stats as rows. If
            # >=50% of first-column values are known statistic names, transpose.
            wide_stats <- c("mean", "sd", "se", "min", "max", "median", "n")
            col1 <- trimws(tolower(as.character(raw[, 1])))
            col1 <- col1[nzchar(col1)]
            if (length(col1) > 0 && mean(col1 %in% wide_stats) >= 0.5) {
              var_names  <- as.character(raw[1, ])
              stat_names <- as.character(raw[, 1])
              traw <- as.data.frame(t(raw[, -1, drop = FALSE]))
              names(traw) <- stat_names[-1]
              raw <- cbind(data.frame(variable = var_names[-1]), traw)
              rownames(raw) <- NULL
            }
            header_row <- NA_integer_
            for (k in seq_len(min(nrow(raw), header_lookahead))) {
              if (!is.null(.find_codebook_cols(trimws(as.character(raw[k, ]))))) {
                header_row <- k
                break
              }
            }
            if (is.na(header_row)) {
              NULL
            } else {
              names(raw) <- trimws(as.character(raw[header_row, ]))
              df <- raw[seq(header_row + 1L, nrow(raw)), , drop = FALSE]
              rownames(df) <- NULL
              .extract_structured_codebook(df, src, observed)
            }
          }
        }
      },
      ods = , fods = {
        # OpenDocument spreadsheet -- LibreOffice/OpenOffice's native format and
        # the default for anyone not using Excel. Same structure as .xlsx, so it
        # shares .extract_spreadsheet_codebook(); only the reader differs.
        # readODS is optional: without it the file falls through to the LLM tier.
        #
        # NOTE .ods (spreadsheet) is not .odt (text document); .odt is handled
        # with the rich-text formats, where only prose can be recovered.
        if (!requireNamespace("readODS", quietly = TRUE)) {
          NULL
        } else {
          .extract_spreadsheet_codebook(
            sheets = function() .ods_sheets_safe(path),
            read = function(sh, header)
              as.data.frame(.read_ods_safe(
                path, sheet = if (is.na(sh)) 1 else sh, col_names = header,
                .name_repair = "unique_quiet")),
            src = src, observed = observed, header_lookahead = header_lookahead,
            only = sheets)
        }
      },
      xlsx = , xls = {
        if (!requireNamespace("readxl", quietly = TRUE) || !.xls_readable(path)) {
          NULL
        } else {
          # without the cells that crash readxl, and a sheet too large to read
          # whole in blocks of rows (.read_excel_safe())
          .extract_spreadsheet_codebook(
            sheets = function() .excel_sheets_safe(path),
            read = function(sh, header)
              as.data.frame(.read_excel_safe(path, sheet = if (is.na(sh)) NULL else sh,
                                             col_names = header,
                                             .name_repair = "unique_quiet")),
            src = src, observed = observed, header_lookahead = header_lookahead,
            only = sheets)
        }
      },
      sav = , dta = , sas7bdat = {
        if (!requireNamespace("haven", quietly = TRUE)) {
          NULL
        } else {
          df <- switch(ext,
            sav      = .read_sav_any(path),
            dta      = haven::read_dta(path),
            sas7bdat = haven::read_sas(path))
          # labels in another encoding repaired (.utf8_repair_df()), as when
          # the file is read as data
          res <- .extract_haven_labels(.utf8_repair_df(as.data.frame(df)), src)
          if (!is.null(res)) attr(res, ".is_haven") <- TRUE
          res
        }
      },
      jasp = {
        # A .jasp carries its own variable/value labels (measurement level +
        # value coding), so it serves as its own codebook. import_jasp() attaches
        # haven-style attributes, so the SAME extractor used for .sav applies.
        df <- tryCatch(import_jasp(path)$data, error = function(e) NULL)
        if (is.null(df)) NULL else {
          res <- .extract_haven_labels(df, src)
          if (!is.null(res)) attr(res, ".is_haven") <- TRUE
          res
        }
      },
      omv = {
        # A .omv (jamovi) carries its own variable/value labels too, exactly like
        # a .jasp -- import_omv() attaches the same haven-style attributes, so the
        # shared .extract_haven_labels() extractor applies with no special-casing.
        df <- tryCatch(import_omv(path)$data, error = function(e) NULL)
        if (is.null(df)) NULL else {
          res <- .extract_haven_labels(df, src)
          if (!is.null(res)) attr(res, ".is_haven") <- TRUE
          res
        }
      },
      qsf = {
        # A Qualtrics survey-definition file: parse_qsf() reads the question
        # wording and response options straight from the survey object. It sets
        # its own parse_method ("qsf"), preserved by the override below.
        parse_qsf(path)
      },
      lss = {
        # A LimeSurvey survey-structure file, read in the same way; it sets
        # its own parse_method ("lss").
        parse_lss(path)
      },
      pdf = {
        # Gated: only PDFs whose opening pages already show variable definitions
        # are handed to the LLM (see .pdf_codebook_lines). character(0) means
        # "deliberately skipped", and is returned as such so the caller does
        # not fall through to the readLines() text dump at the end of this
        # function.
        .pdf_codebook_lines(path)
      },
      docx = , rtf = , odt = {
        text <- .extract_rich_text(path, ext)
        if (nchar(trimws(text)) < 10) NULL else strsplit(text, "\n")[[1]]
      },
      NULL
    ),
    metacheck_out_of_memory = function(e) {
      .warn_out_of_memory(e)   # see .run_memory_guarded()
      NULL
    },
    error = function(e) NULL
  )

  # Rich-text formats hand back a character vector of lines for the LLM tier.
  if (is.character(result) && !is.data.frame(result)) return(result)

  if (!is.null(result) && is.data.frame(result) && nrow(result) > 0) {
    # A parser that already stamped its own method (e.g. parse_qsf -> "qsf")
    # keeps it; otherwise haven files are "haven" and the rest "structured".
    if (!"parse_method" %in% names(result) ||
        all(is.na(result$parse_method)))
      result$parse_method <- if (isTRUE(attr(result, ".is_haven"))) "haven"
                             else "structured"
    attr(result, ".is_haven") <- NULL
    # Scope every definition from this file to the caller-supplied study group
    # (see the `group` parameter doc above) -- every extractor above sets its own
    # `group` column to NA_character_ internally, so stamping it here in ONE
    # place, after dispatch, is simpler than threading `group` through each of
    # them individually.
    if ("group" %in% names(result) && !is.na(group) && nzchar(group))
      result$group <- group
    return(result)
  }

  # No structured definitions: return raw lines so the caller can try the LLM.
  # Not for a binary format, whose "lines" are the bytes of a zip or of a
  # statistics program's file (an .xlsx whose sheets held no definitions gave
  # "PK\003\004..." to the LLM, #651).
  if (ext %in% c("xlsx", "xls", "ods", "sav", "dta", "sas7bdat", "jasp", "omv", "zip"))
    return(NULL)
  tryCatch(.utf8_lines(readLines(path, warn = FALSE)), error = function(e) NULL)
}

