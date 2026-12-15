# -- The result of the scale_check module --------------------------------------
# `found` holds codebook_check's scale results (its extract_scales = TRUE):
# scale_groups (one row per set of columns kept as a scale), scale_report
# (what its report says about them), scales_osd, scale_unassigned and
# scale_groups_dropped. Returns the module's output: nothing to report ("na")
# when no set of columns could be a scale; yellow when something could be a
# scale but was not recognised as one (a set without a name, or named with
# medium or low confidence, or after what it measures and not after an
# instrument (#850), a score without its items, or a file with rating
# columns in no scale); green otherwise.
.scale_check_result <- function(paper, found) {
  groups <- found$scale_groups
  unassigned <- found$scale_unassigned
  lines <- as.character(found$scale_report %||% character(0))
  # codebook_check's note that it found no set of columns, which it gives
  # without an LLM, is no finding
  note <- grep("^No set of columns in the data files was recognised as a scale", lines)
  if (length(note)) lines <- lines[-c(note, (note - 1)[lines[note - 1] %in% "#### Scales"])]
  n_groups <- NROW(groups)
  n_left <- NROW(unassigned)
  chr <- function(x, n) if (is.null(x)) rep(NA_character_, n) else as.character(x)

  table <- data.frame(paper_id = character(0), source_file = character(0), abbreviation = character(0),
                      n_columns = integer(0), scale = character(0), confidence = character(0),
                      scale_source = character(0), recognised = logical(0))
  n_named <- 0L
  n_unsure <- 0L
  n_topic <- 0L
  n_orphan <- 0L
  if (n_groups > 0) {
    named <- !is.na(chr(groups$scale, n_groups)) & nzchar(chr(groups$scale, n_groups))
    unsure <- named & chr(groups$confidence, n_groups) %in% c("medium", "low")
    # named after what the paper says is measured, not an instrument (#850)
    topic <- named & !unsure & chr(groups$scale_source, n_groups) %in% "topic"
    # a score whose scale has no set of item columns (as codebook_check reports it)
    totals <- if ("totals_only" %in% names(groups)) groups$totals_only %in% TRUE & named else rep(FALSE, n_groups)
    orphan <- totals & !(tolower(groups$scale) %in% unique(tolower(groups$scale[!totals & named])))
    table <- data.frame(
      paper_id = if ("paper_id" %in% names(groups)) as.character(groups$paper_id) else .first_paper_id(paper, groups),
      source_file = chr(groups$source_file, n_groups),
      abbreviation = chr(groups$prefix, n_groups),
      n_columns = as.integer(groups$n_columns %||% lengths(groups$columns)),
      scale = chr(groups$scale, n_groups),
      confidence = chr(groups$confidence, n_groups),
      scale_source = chr(groups$scale_source, n_groups),
      recognised = named & !unsure & !topic & !orphan)
    n_named <- sum(named)
    n_unsure <- sum(unsure)
    n_topic <- sum(topic & !orphan)
    n_orphan <- sum(orphan)
  }
  n_unnamed <- n_groups - n_named
  could_be <- n_unnamed + n_unsure + n_topic + n_orphan + n_left

  s <- function(n) if (n == 1) "" else "s"
  if (n_groups == 0 && n_left == 0) {
    # the paper may still describe instruments whose items are not in the data
    tl <- if (length(lines)) "info" else "na"
    summary_text <- "We found no columns in the shared data that could be the items of a scale."
  } else if (could_be == 0) {
    tl <- "green"
    summary_text <- sprintf("We found %d scale%s in the shared data, each matched to a named instrument.",
                            n_groups, s(n_groups))
  } else {
    tl <- "yellow"
    what <- c(
      if (n_unnamed > 0) sprintf("%d set%s of columns that we could not name", n_unnamed, s(n_unnamed)),
      if (n_unsure > 0) sprintf("%d scale%s named with medium or low confidence", n_unsure, s(n_unsure)),
      if (n_topic > 0) sprintf("%d scale%s named after what %s measure%s, not after an instrument",
                               n_topic, s(n_topic), if (n_topic == 1) "it" else "they",
                               if (n_topic == 1) "s" else ""),
      if (n_orphan > 0) sprintf("%d score%s without item columns", n_orphan, s(n_orphan)),
      if (n_left > 0) sprintf("%d file%s with rating columns in no scale", n_left, s(n_left)))
    summary_text <- sprintf("We found %d scale%s in the shared data, and columns that could be a scale but were not recognised as one: %s.",
                            n_groups - n_unnamed, s(n_groups - n_unnamed), paste(what, collapse = ", "))
  }

  ids <- unique(table$paper_id)
  if (!length(ids)) ids <- .first_paper_id(paper, groups)
  per <- function(x) vapply(ids, function(i) sum(x[table$paper_id %in% i]), numeric(1), USE.NAMES = FALSE)
  summary_table <- data.frame(paper_id = ids)
  summary_table$scales_n <- if (n_groups) per(rep(1, n_groups)) else 0
  summary_table$scales_recognised_n <- if (n_groups) per(table$recognised) else 0
  summary_table$scales_not_recognised_n <- summary_table$scales_n - summary_table$scales_recognised_n
  # (codebook_check gives these per run, not per paper)
  summary_table$rating_files_no_scale_n <- n_left

  list(
    table = table,
    scales_osd = found$scales_osd,
    scale_unassigned = unassigned,
    scale_groups_dropped = found$scale_groups_dropped,
    summary_table = summary_table,
    na_replace = c(scales_n = 0, scales_recognised_n = 0, scales_not_recognised_n = 0,
                   rating_files_no_scale_n = 0),
    traffic_light = tl,
    report = lines,
    summary_text = summary_text
  )
}
