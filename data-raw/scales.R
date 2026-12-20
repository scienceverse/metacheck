# Build `scales`: a curated dictionary of psychometric instruments used by
# codebook_check to identify scales in shared data. One row per instrument.
#
# Sources:
#   * The `scale_meta` dataset (data-raw/scale_items.R), harvested from the
#     OpenScales .osd definition files: ~1,061 instruments, of which the ones
#     safe to match against prose (`text_ok`) become dictionary rows.
#   * Curated additions: one finished list, data-raw/scales_curated.csv:
#     widely-used instruments not in OpenScales, hand-selected from published
#     scale indexes, and names from the lists in the Synthometricon repository
#     (see below).
#
# Why scale_meta and not manifest.json: the manifest lists ~204 instruments,
# while the repo ships ~1,095 .osd definitions. Building from the manifest left
# 862 instruments (70,070 items, 2,838 reverse-keyed) with item-level data that
# NO name lookup could reach — `code` resolved for only 199 rows. Sourcing both
# tables from the same place keeps `scales$code` a working join key into
# scale_meta / scale_items / scale_scoring by construction.
#
# `text_ok` gates entry: it is FALSE for short/generic names and for ALL PhenX
# entries, which are named after the construct measured ("Insomnia", "General
# Well-being") rather than the instrument. Those are real measures with usable
# items, but their names match ordinary methods prose, so they must never enter
# a dictionary that is regex-scanned against a manuscript. Their items stay
# reachable by `code` for anything that already knows which instrument it has.
#
# Columns:
#   name    canonical full name (used to build a tolerant name-match regex)
#   acronym short trigger (>= 2 chars, not a common English word); "" when none
#   code    OpenScales code ("" for curated additions); joins to `scale_meta`,
#           `scale_items` and `scale_scoring` for item wording, subscales and
#           reverse-coding — see data-raw/scale_items.R
#   source  "openscales" | "curated"
#
# NOTE: the manifest fetched here is METADATA ONLY (~204 records, no items).
# The OpenScales repo itself ships ~1,095 .osd definitions carrying item text,
# subscale structure and per-item scoring weights. Those are harvested
# separately by data-raw/scale_items.R; this file stays name/acronym-only
# because that is all codebook_check's matcher needs.
#
# Acronyms are kept even when they COLLIDE (e.g. AQ = Autism Spectrum Quotient
# and Aggression Questionnaire): codebook_check disambiguates a collision from
# the codebook item wording and the paper text, and abstains when it cannot.
# Duplicates (same instrument under a slightly different name) ARE removed;
# genuine different-instrument collisions are KEPT.

# ── OpenScales instruments (from the harvested .osd definitions) ──────────────
# Run data-raw/scale_items.R first: it builds `scale_meta` from the .osd files.
# Falls back to the installed dataset so this script can be run on its own.
`%||%` <- function(a, b) if (is.null(a)) b else a
if (!exists("scale_meta")) {
  f <- file.path("data", "scale_meta.rda")
  if (file.exists(f)) load(f) else
    stop("scale_meta not found. Run data-raw/scale_items.R first.")
}

# Only instruments safe to match against running text (see `text_ok` above).
open_df <- data.frame(
  name    = as.character(scale_meta$name),
  acronym = as.character(scale_meta$acronym),
  code    = as.character(scale_meta$code),
  source  = "openscales"
)[scale_meta$text_ok, , drop = FALSE]
open_df <- open_df[nzchar(trimws(open_df$name)), , drop = FALSE]
rownames(open_df) <- NULL

# ── Curated additions (instruments not in OpenScales) ─────────────────────────
# One finished list, data-raw/scales_curated.csv (name, acronym, list, doi):
#   * list "hand-picked: <group>": widely-used instruments, hand-selected from
#     published scale indexes (arabpsychology.com CC-BY list; Wikipedia list of
#     psychiatric rating scales);
#   * the other lists: names from the lists in the Synthometricon repository
#     (synth-science/synthometricon, MIT licence; branch archive/main, commits
#     21faaed and 0c6ae54 of 2026-09-18/19): "hunt targets" and "top 200
#     missing" (the most used instruments of APA PsycTests its corpus lacked;
#     the hunt targets with abbreviation), "SSN matches" and "ALIGNS matches"
#     (instruments matched to those two sources), "ALIGNS <catalogue>" (the
#     ALIGNS item corpus of Larsen et al., from public catalogues) and "SSN"
#     (the Semantic Scale Network, Rosenbusch, Wanders & Pit, 2020, CC BY 4.0,
#     https://osf.io/y87pe/). Lower-case names were written in Title Case.
#     Left out: names without a word besides generic words, names that name a
#     topic (.scale_name_is_topic()), subscales, experimental tasks (they
#     belong in `tasks`), and four that are not a set of items or are in the
#     list under another name. Each name was then checked by hand (2026-12-17):
#     names that do not single out one instrument ("Depression Scale",
#     "Coping Measure"), misspelled or cut-off duplicates, and versions made
#     for one study were removed; cut-off names were given the instrument's
#     full name and three wrong abbreviations were corrected. A language,
#     adapted or modified version was given its instrument's name; a catalogue abbreviation that does not
#     begin with the first letter of one of the name's words was dropped, and
#     so was QOL (it abbreviates quality of life itself).
# Collisions intentional (AQ, MFQ, RAS, SDS, SSS, ...). Duplicates of OpenScales
# entries, and of rows earlier in the list, are dropped by the merge step below.
curated <- utils::read.csv("data-raw/scales_curated.csv", encoding = "UTF-8")
curated <- data.frame(name = curated$name,
                      acronym = ifelse(is.na(curated$acronym), "", curated$acronym))
curated$code   <- ""
curated$source <- "curated"

# ── Curation helpers (kept identical in spirit to codebook_check's matcher) ────

# Common English / ambiguous 2-3 letter tokens that are never a usable acronym.
common_words <- c("ACE","AIM","CARE","COPE","FACE","FEAR","GAIN","HOPE","LIFE",
  "LOVE","MOOD","PAIN","REST","RISK","SELF","TEAM","TIME","WORK","MI","DT","AS",
  "IS","IT","OR","SO","US","NEW","OLD","MAP","KEY","SET","GET","RUN","WIN","SUM",
  "MAX","MIN","ONE","TWO","BIG")

acr_key <- function(a) toupper(gsub("[^A-Za-z0-9]", "", a %||% ""))
acr_ok  <- function(a) {
  k <- acr_key(a)
  nchar(k) >= 2 & !(k %in% common_words)
}

# Content tokens of a name: alnum words minus generic scale-type words, so two
# DIFFERENT instruments that both contain "Self ... Scale" are not merged.
generic_tok <- c("scale","scales","questionnaire","inventory","test","index",
  "survey","measure","checklist","rating","self","short","form","revised",
  "brief","version","the","of","for","and","a","an","in","to","assessment",
  "schedule","screen","screening")
content_tokens <- function(s) {
  toks <- unlist(strsplit(tolower(s), "[^a-z0-9]+"))
  toks <- toks[nzchar(toks) & !(toks %in% generic_tok)]
  unique(toks)
}

# ── Merge curated onto OpenScales, dropping duplicates but KEEPING collisions ──
# A curated row is a duplicate when its name matches an existing name exactly, OR
# it shares a usable acronym AND >=60% of the shorter name's CONTENT tokens with
# an existing scale carrying that acronym (same instrument, different spelling).
scales <- open_df
norm_name <- function(s) gsub("[^a-z0-9]", "", tolower(s))
seen_norm <- norm_name(scales$name)
# acronym -> names already present (for the collision-vs-duplicate test)
acr_names <- split(scales$name, acr_key(scales$acronym))

is_duplicate <- function(nm, acr) {
  if (norm_name(nm) %in% seen_norm) return(TRUE)
  if (!acr_ok(acr)) return(FALSE)
  existing <- acr_names[[acr_key(acr)]]
  if (is.null(existing)) return(FALSE)
  a <- content_tokens(nm)
  for (ex in existing) {
    b <- content_tokens(ex)
    if (length(a) == 0 || length(b) == 0) next
    ov <- length(intersect(a, b))
    if (ov >= 0.6 * min(length(a), length(b))) return(TRUE)
  }
  FALSE
}

keep <- logical(nrow(curated))
for (i in seq_len(nrow(curated))) {
  nm <- curated$name[i]; acr <- curated$acronym[i]
  if (is_duplicate(nm, acr)) { keep[i] <- FALSE; next }
  keep[i] <- TRUE
  seen_norm <- c(seen_norm, norm_name(nm))
  if (acr_ok(acr)) {
    k <- acr_key(acr)
    acr_names[[k]] <- c(acr_names[[k]], nm)
  }
}
scales <- rbind(scales, curated[keep, , drop = FALSE])

# Blank out acronyms that fail the safety rule (they become name-only entries).
scales$acronym[!vapply(scales$acronym, acr_ok, logical(1))] <- ""
rownames(scales) <- NULL

message(sprintf("scales: %d total (%d openscales + %d curated) | %d with acronym",
                nrow(scales), sum(scales$source == "openscales"),
                sum(scales$source == "curated"), sum(nzchar(scales$acronym))))
message(sprintf("        %d rows carry a code that resolves to item-level data",
                sum(nzchar(scales$code) & scales$code %in% scale_meta$code)))

usethis::use_data(scales, overwrite = TRUE, compress = "xz")
usethis::use_r("scales")
