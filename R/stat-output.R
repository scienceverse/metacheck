# Serialise extracted JASP/jamovi result tables (from read_stat_tables()) two
# ways, from ONE extraction:
#   * stat_results_long()  -> a flat, queryable data.frame (one row per cell:
#     analysis / row label / statistic / STATO iri / value) for the scienceverse
#     SQLite DB, matching how other module output is flattened into it;
#   * stat_output_json()   -> a complete, structured statistical-output document
#     (schema/schema_version, paper_id, source_file, source_format, and an
#     analyses[] array, each with results[] carrying result_id/row_label/values)
#     for the run logs, built from the rows of stat_results_long() so the two
#     hold the same values. This is a metacheck-NATIVE schema, in the character of
#     OSD/DDI-Lifecycle/Psych-DS: a flat, self-describing JSON document with a
#     small set of named sections, every field open. It replaced an earlier
#     ISA-JSON-modelled version (Investigation/Study/Material vocabulary
#     borrowed from the life-sciences ISA model) that validated against a real
#     external schema but forced statistics into containers (a t-test result as
#     a "Material") that vocabulary was never designed to hold — a repurposing
#     metacheck itself invented, not an established convention. Dropping ISA
#     removes that mismatch entirely; there is no external schema to conform to
#     here, by design.
# Column -> STATO typing is via stato_type_column() (R/stato-map.R): a verified
# STATO class where one exists, else a metacheck-minted statistic term, else the
# header text as a nominal label (never dropped).
#
# Every result ROW gets a stable id, via .stat_result_ids() (the TABLE's
# base id) plus a per-row suffix; every VALUE of that row gets the row's id
# plus the name of its own column (see stat_results_long()). The base id is the
# CODENAME (source_file) that produced the table plus a POSITIONAL locator —
#   * an executed R script: the source LINE the statement started on, from
#     read_r_output()'s echo-based line attribution (`l<line>`), plus
#     `line_seq` (that result TABLE's 1-based position among results sharing
#     the SAME line — a loop calling t.test() each iteration prints several
#     result tables off one source line);
#   * a JASP/jamovi extraction: there is no source line for a GUI-driven
#     analysis, so `table_index` (the table's 1-based ordinal position in the
#     rendered document, from read_stat_tables()) plays the same role a line
#     number plays for R.
# `_r<row>` (that row's 1-based position within the table) turns the table's
# base id into a unique per-ROW id, since one result table commonly holds
# several rows (one per comparison/predictor/group); the column's name after
# it gives the id of one value, the level a reader actually wants to trace
# ("which line/table produced THIS reported t-value").
# The whole id is sanitised to lower-case letters/digits/underscores only —
# every separator (the `#` that used to join source_file to the locator, `.`
# in a filename, spaces in an analysis heading) becomes `_` — so result_id is
# always a single safe token, usable as a filename or a column value without
# further escaping.
# .stat_sanitize_id() is defined in R/stat_helpers.R (one copy only, #482).

# One base (per-TABLE) result_id per element of `tables`
# (read_stat_tables()/read_r_output()'s return shape), stamped in the SAME
# order those tables are walked elsewhere in this file. Callers append
# `_r<row>` per row to get the id of a row. `source_file` is required (unlike
# before, where it was appended by each caller separately) so the whole id can
# be sanitised as ONE token here, in one place.
.stat_result_ids <- function(tables, source_file = NA_character_) {
  src <- .stat_source_prefix(source_file)
  locator <- vapply(tables, function(tb) {
    if (!is.null(tb[["line"]]) && !is.na(tb[["line"]])) {
      seq_n <- tb$line_seq %||% 1L
      paste0("l", tb[["line"]], "_", seq_n)
    } else if (!is.null(tb$table_index) && !is.na(tb$table_index)) {
      paste0("t", tb$table_index)
    } else if (!is.null(tb$analysis) && !is.na(tb$analysis) && nzchar(tb$analysis)) {
      tb$analysis
    } else "result"
  }, character(1))
  ids <- paste0(src, "_", locator)
  # A locator can still repeat across TABLES (e.g. the analysis-heading
  # fallback with no line/table_index, if a heading recurs) — disambiguate
  # with a trailing counter before row-suffixing, same intent as before.
  stats::ave(ids, ids, FUN = function(x)
    if (length(x) == 1) x else paste0(x, "_", seq_along(x)))
}

# The TEST-level grouping key: which statistics belong to the same analysis.
#
# `result_id` identifies one ROW of one table, which is already the right unit
# for a test reported from a single call (an R t.test yields t, df, p, both
# group means and the CI bounds under one id). But a GUI analysis is split
# across several tables — JASP puts a regression's F-test in an "ANOVA" table,
# its coefficients in "Coefficients", its R² in "Model Summary" — and a paper
# reports those together. `test_id` is what re-unites them.
#
# It keys on the FORMAT'S OWN analysis identity, never on text:
#   * JASP    — the `id` of the analysis in analyses.json (4, 5, 6, ...);
#   * jamovi  — the AnalysisResponse's `analysisId` (104, 108, ...);
#   * R       — the source line, since one statement is one analysis.
# Using the format's id matters: five separate regressions in one .jasp all
# carry the name "RegressionLinear", so grouping on the NAME would fuse five
# distinct tests into one, while their ids (4-8) keep them apart.
#
# The row label is appended because one analysis' table can hold several
# INDEPENDENT results — a Coefficients table has one row per predictor, and
# each predictor's t/p/CI is its own reportable test. Without it, every
# predictor in a model would collapse into a single group.
.stat_test_id <- function(tb, source_file, base_id, row_label = "") {
  aid <- tb$analysis_id %||% NA
  anchor <- if (length(aid) == 1 && !is.na(aid) && nzchar(as.character(aid)))
    paste0("a", as.character(aid))
  else if (!is.null(tb[["line"]]) && !is.na(tb[["line"]]))
    # `line_seq` must be part of the anchor, not just the line: a loop
    # (`for (o in outcomes) print(t.test(...))`) prints SEVERAL independent
    # tests from ONE source line, and grouping on the line alone would merge
    # them into a single test. line_seq is exactly the within-line counter that
    # keeps them apart.
    paste0("l", tb[["line"]], "_", tb$line_seq %||% 1L)
  else sub("_r[0-9]+$", "", base_id)   # fall back to the table's own base id
  src <- .stat_source_prefix(source_file)
  # the base id already starts with the source prefix: it was repeated
  # ("odd_name_spv_odd_name_spv_t3_a") (U138)
  anchor <- sub(paste0("^", src, "_"), "", anchor)
  .stat_sanitize_id(paste(src, anchor, row_label, sep = "_"))
}

# .STAT_PLACEHOLDERS is defined in R/stat_helpers.R (one copy only, #482).
# .stat_is_placeholder() is defined in R/stat_helpers.R (one copy only, #482).

# .stat_is_label_col() is defined in R/stat_helpers.R (one copy only, #482).

# A column that typed to plain "df" (a single degrees-of-freedom, STATO
# STATO:0000069 — see .STATO_MAP in stato-map.R) but whose CELL holds a
# comma-separated pair ("2, 560") is really an F-test's numerator/
# denominator df printed as one string — afex::aov_car()/aov_ez() and
# similar ANOVA-table printers do this; jamovi/JASP give df1/df2 their own
# columns instead, so this only ever fires for R-console-sourced tables.
# Returns a list of list(name, value, typ) — one entry per half, each
# re-typed via stato_type_column() against "df1"/"df2" (already-mapped
# keys) — or NULL when `val` is not this shape, or when `typ` is not
# already a plain "df" (so a genuinely different column that merely
# CONTAINS a comma, e.g. a row-label-shaped cell, is never mistaken for
# this). Guarded on BOTH halves parsing as real numbers, so a value like
# "a, b" (not degrees of freedom at all) is left untouched, consistent with
# every other "do not guess" boundary in this file.
.split_combined_df <- function(val, typ) {
  if (is.null(typ) || !identical(typ$termAccession,
      "http://purl.obolibrary.org/obo/STATO_0000069")) return(NULL)
  m <- regmatches(val, regexec("^([0-9.]+)\\s*,\\s*([0-9.]+)$", val))[[1]]
  if (length(m) != 3) return(NULL)
  if (is.na(suppressWarnings(as.numeric(m[[2]]))) ||
      is.na(suppressWarnings(as.numeric(m[[3]])))) return(NULL)
  list(
    list(name = "df1", value = m[[2]], typ = stato_type_column("df1")),
    list(name = "df2", value = m[[3]], typ = stato_type_column("df2"))
  )
}

#' Flatten extracted result tables into one queryable long data frame
#'
#' Turns the nested output of [read_stat_tables()] into a tidy long table: one
#' row per (analysis, table, result-row, statistic) cell, carrying the STATO
#' typing. This is the form stored in the scienceverse SQLite database, and the
#' basis for later matching of extracted results against the manuscript.
#' [stat_output_json()] holds the same rows, put back under their table and
#' row.
#'
#' @param tables the list returned by [read_stat_tables()] or [read_r_output()]
#' @param paper_id optional paper id / DOI to stamp on every row
#' @param source_file optional name of the file the tables were extracted from
#'   (e.g. the `.jasp`/`.omv` basename, or the script name for run-R output),
#'   recorded on every row as provenance for downstream matching, and as the
#'   `result_id` prefix (see below)
#'
#' @returns a data.frame with columns `paper_id`, `source_file`, `test_id`,
#'   `result_id`, `analysis`, `table_title`, `row_label`, `statistic`,
#'   `stato_label`, `stato_iri`, `value` and `model_ref`. `test_id` is shared by
#'   the values of one analysis that a paper reports together. `model_ref` is
#'   the name of the fitted model an R statement worked on, where known.
#'   `result_id` identifies ONE CELL — one statistic
#'   of one code row — sanitised to lower-case letters/digits/underscores:
#'   `<source_file>_l<line>_<line_seq>_r<row>_<statistic>` for an executed R
#'   script (from [read_r_output()]'s echo-based line attribution), or
#'   `<source_file>_t<table_index>_r<row>_<statistic>` for a JASP/jamovi
#'   extraction (no source line exists there, so the table's ordinal position
#'   in the rendered document stands in for one); `row` is the 1-based
#'   position of this result within its table, and `statistic` is that cell's
#'   own column header, sanitised the same way and disambiguated with a
#'   trailing counter on the rare repeat within one row (a coefficients matrix
#'   with a duplicated header). The values of one row share everything before
#'   the trailing `_<statistic>`; that shared start is the `result_id` of the
#'   row in [stat_output_json()]. A cell with two degrees of freedom
#'   (`"2, 560"`) gives two rows, `..._df_df1` and `..._df_df2`.
#'   Empty frame (same columns) when there is nothing to flatten.
#' @export
#' @examples
#' out <- utils::capture.output(t.test(extra ~ group, data = sleep))
#' long <- stat_results_long(read_r_output(out))
#' long[, c("statistic", "stato_label", "value")]
stat_results_long <- function(tables, paper_id = NA_character_,
                              source_file = NA_character_) {
  cells <- .stat_results_cells(tables, paper_id, source_file)
  cells[setdiff(names(cells), c("table_no", "row_no"))]
}

# The rows of stat_results_long() with two more columns: `table_no`, the
# position of the value's table in `tables`, and `row_no`, the row of that
# table the value stands in. stat_output_json() needs them to put each value
# back under its table and row; both functions take their values from here, so
# that the two forms of one extraction cannot differ.
.stat_results_cells <- function(tables, paper_id = NA_character_,
                                source_file = NA_character_) {
  empty <- data.frame(paper_id = character(0), source_file = character(0),
                      test_id = character(0), result_id = character(0),
                      analysis = character(0),
                      table_title = character(0), row_label = character(0),
                      statistic = character(0), stato_label = character(0),
                      stato_iri = character(0), value = character(0),
                      model_ref = character(0), table_no = integer(0),
                      row_no = integer(0))
  if (is.null(tables) || length(tables) == 0) return(empty)

  base_ids <- .stat_result_ids(tables, source_file)

  rows <- lapply(seq_along(tables), function(ti) {
    tb <- tables[[ti]]
    df <- tb[["data"]]
    if (is.null(df) || !nrow(df) || !ncol(df)) return(NULL)
    # A .spv CHART entry (import_spv()'s is_chart = TRUE; see R/spv.R's
    # .spv_decode_chart()) has `x`/`y` point-coordinate columns, not a result
    # table -- extracting "statistics" from it would misread plot data as
    # typed values. Chart entries are display-only and carry no statistic to
    # match against a paper's reported results, so they are skipped here
    # exactly like a table with no statistic columns at all.
    if (isTRUE(tb$is_chart)) return(NULL)
    headers <- names(df)
    # The source format's own per-column role declarations, when it made any
    # (jamovi does; see read_stat_tables()). NULL entries fall back to content.
    roles <- attr(df, "col_roles") %||% list()
    # Identify label columns (row keys) vs statistic columns.
    is_label <- vapply(seq_along(headers), function(c)
      .stat_is_label_col(headers[[c]], df[[c]], roles[[headers[[c]]]]),
      logical(1))
    label_cols <- which(is_label); stat_cols <- which(!is_label)
    # A column that is only the row number, under a default name (V1, X, ...1,
    # rownames): a printed data frame or data.table numbers its rows so, and
    # "V1 = 1, 2, 3" was the most common name in the corpus runs' stored
    # output, 1,467 values (#648)
    is_row_no <- vapply(stat_cols, function(ci) {
      grepl("^(V[0-9]+|X[0-9]*|\\.\\.\\.[0-9]+|rownames?|row|)$", trimws(headers[[ci]])) &&
        identical(suppressWarnings(as.numeric(trimws(as.character(df[[ci]])))), as.numeric(seq_len(nrow(df))))
    }, logical(1))
    stat_cols <- stat_cols[!is_row_no]
    if (!length(stat_cols)) return(NULL)

    # What a column header says it holds: a statistic the vocabulary knows
    # (typed), or nothing. A header that is itself a number ("0.61", "<2e-16",
    # a value of the row above taken as the header, as in the HTML of
    # knitr::kable() tables) or no header at all (V3, V7: the reader found
    # none) says nothing, so an untyped value under it is no result (#648, K8e:
    # 55,599 of 255,615 values stored in 118 runs, none typed).
    typed_col <- vapply(stat_cols, function(ci)
      nzchar(stato_type_column(headers[[ci]], tb$call_fn)$termSource %||% ""), logical(1))
    no_name <- grepl("^(V[0-9]+|\\s*[<>]?\\s*-?[0-9][0-9.]*(e[-+]?[0-9]+)?\\s*)$", headers[stat_cols],
                     ignore.case = TRUE)
    # A printed data frame numbers its rows, while a result table labels each
    # row with what it is about (a predictor, a parameter). A numbered table
    # of more than 20 rows in which no column names a statistic is therefore
    # a listing of data ("subjID | session | choice | outcome", 125 rows), not
    # results: 29,483 values in 35 such tables of 118 runs (#648, K8e).
    # (an .spv table, see below, has one generic "value" column instead)
    spv_table <- !is.null(attr(df, "spv_row_dims"))
    if (!spv_table && any(is_row_no) && nrow(df) > 20 && !any(typed_col)) return(NULL)
    stat_cols <- stat_cols[typed_col | !no_name | spv_table]
    if (!length(stat_cols)) return(NULL)

    # An .spv table (see R/spv.R) is LONG/tidy: one column per
    # row/column/layer DIMENSION holding that cell's category label, plus a
    # single generic "value" column -- the statistic's own NAME sits as a
    # cell value inside one of the label columns (conventionally one named
    # "Statistics"), never as a column header the way JASP/jamovi/R report
    # it. Both .spv readers give the table the attribute `spv_row_dims`, and
    # that is the sign of this shape. `tb$syntax` is no sign of it: the Stata
    # and Mplus readers set it too, and their tables name each statistic in a
    # column header.
    # When present, the "Statistics"-named label column (falling back to the
    # first label column if none is literally named that, since a table like
    # UNIANOVA's "Between Subjects Factors" genuinely has no such column and
    # types nothing) supplies the row's real statistic identity via
    # .spv_stato_type_label(), and headers[[ci]] (always the literal string
    # "value") is never used for typing.
    is_spv <- spv_table
    stats_col <- if (is_spv) {
      exact <- label_cols[tolower(trimws(headers[label_cols])) == "statistics"]
      if (length(exact)) exact[[1]] else NA_integer_
    } else NA_integer_

    # The same for every row of the table, so computed once before the rows:
    # the id part of each statistic column, and its type. Disambiguate a
    # statistic name repeated within a ROW (e.g. a coefficients matrix with a
    # duplicated header) with a trailing counter, same intent as
    # .stat_result_ids()'s locator disambiguation above — so the per-cell id
    # below is unique even in that edge case.
    stat_slugs <- vapply(headers[stat_cols], .stat_sanitize_id, character(1))
    stat_slugs <- stats::ave(stat_slugs, stat_slugs, FUN = function(x)
      if (length(x) == 1) x else paste0(x, "_", seq_along(x)))
    col_typ <- if (is_spv) NULL else lapply(headers[stat_cols], stato_type_column, tb$call_fn)
    per_row <- lapply(seq_len(nrow(df)), function(ri) {
      # For an .spv table, the "Statistics" column's own value IS the
      # statistic name (typed separately below), not part of the row's
      # identifying label — excluded here so a row_label reads "BlackChosen"
      # rather than the redundant "Sig. (2-tailed) BlackChosen".
      row_label_cols <- if (is_spv && !is.na(stats_col))
        setdiff(label_cols, stats_col) else label_cols
      row_label <- paste(trimws(as.character(df[ri, row_label_cols, drop = TRUE])),
                         collapse = " ")
      row_label <- trimws(gsub("\\s+", " ", row_label))
      row_id <- paste0(base_ids[[ti]], "_r", ri)
      row_test_id <- .stat_test_id(tb, source_file, base_ids[[ti]], row_label)
      cells <- lapply(seq_along(stat_cols), function(si) {
        ci <- stat_cols[si]
        val <- trimws(as.character(df[ri, ci]))
        if (.stat_is_placeholder(val)) return(NULL)
        # .spv: type from the row's OWN "Statistics" cell value (there is no
        # header to type — every stat_cols header is the literal "value").
        # No such column (e.g. a factor-level listing table with no
        # statistic identity at all) leaves it untyped, same guaranteed
        # fallback stato_type_column() gives an unmapped header.
        stat_name <- if (is_spv && !is.na(stats_col))
          trimws(as.character(df[ri, stats_col])) else headers[[ci]]
        typ <- if (is_spv)
          (if (!is.na(stats_col)) .spv_stato_type_label(stat_name) else
             list(annotationValue = "", termSource = "", termAccession = ""))
          else col_typ[[si]]
        # A model summary's "Correlation of Fixed Effects" table has one
        # column PER PREDICTOR, header'd with that predictor's own (often
        # R-truncated) name — "(Intr)", "abs_wn" for abs_own — never a
        # statistic name a header lookup could recognise. Every cell in this
        # table IS a correlation coefficient between two fixed effects, by
        # the table's own heading, regardless of what its column happens to
        # be called; only fired when the header lookup found nothing, so a
        # column that DOES name a real statistic (unlikely here, but not
        # impossible) still wins on its own merits.
        if (!nzchar(typ$termSource) &&
            identical(tb$analysis %||% "", "Correlation of Fixed Effects")) {
          typ <- list(annotationValue = "Pearson's correlation coefficient",
                     termSource = "STATO",
                     termAccession = "http://purl.obolibrary.org/obo/STATO_0000280")
        }
        # A combined df cell ("2, 560" — afex::aov_car()/aov_ez() and similar
        # ANOVA-table printers show numerator/denominator df as ONE cell
        # under a single "df" header, unlike jamovi/JASP, which give df1/df2
        # their own columns). Detected on the CELL VALUE, not the header
        # alone: a column that already typed to plain "df" (STATO:0000069,
        # a single degrees-of-freedom) but whose value is "N, M" is split
        # into two cells, re-typed as df1/df2 (already-mapped STATO keys —
        # see .STATO_MAP) so match_reported_output() can compare each half
        # against a reported df1=.../df2=... component independently, the
        # same way an F-test's df ever matches at all. .r_output_tables()
        # (R/r-output.R) already protects the cell's own internal comma-space
        # from being misread as a column gutter during extraction, so by the
        # time this function sees it, "2, 560" is intact as one string.
        combined_df <- .split_combined_df(val, typ)
        if (!is.null(combined_df)) {
          return(dplyr::bind_rows(lapply(combined_df, function(cd)
            list(paper_id = paper_id,
                 source_file = source_file,
                 test_id = row_test_id,
                 result_id = .stat_sanitize_id(paste0(
                   row_id, "_", stat_slugs[si], "_", cd$name)),
                 analysis = tb$analysis %||% NA_character_,
                 table_title = tb$title %||% NA_character_,
                 row_label = row_label,
                 statistic = cd$name,
                 stato_label = cd$typ$annotationValue,
                 stato_iri = cd$typ$termAccession,
                 value = cd$value,
                 model_ref = tb$model_ref %||% NA_character_,
                 table_no = ti,
                 row_no = ri))))
        }
        # a list, not a data frame: one data frame per value took most of
        # the time of a large table; bind_rows() makes the rows from the lists
        list(paper_id = paper_id,
             source_file = source_file,
             test_id = row_test_id,
             # ONE CELL: the row's id plus this cell's own (disambiguated)
             # statistic slug, so every result in the file is unique —
             # not just every ROW (several statistics share one row).
             result_id = .stat_sanitize_id(paste0(row_id, "_", stat_slugs[si])),
             analysis = tb$analysis %||% NA_character_,
             table_title = tb$title %||% NA_character_,
             row_label = row_label,
             statistic = stat_name,
             stato_label = typ$annotationValue,
             stato_iri = typ$termAccession,
             value = val,
             # The fitted-model object this table's call operated on
             # (e.g. "m_vid"), resolved through simple assignment chains
             # by read_r_output() — NA for JASP/jamovi tables (no R call
             # produced them) and for any R call read_r_output() could
             # not resolve to a bare object reference.
             model_ref = tb$model_ref %||% NA_character_,
             table_no = ti,
             row_no = ri)
      })
      dplyr::bind_rows(Filter(Negate(is.null), cells))
    })
    dplyr::bind_rows(per_row)
  })
  out <- as.data.frame(dplyr::bind_rows(Filter(Negate(is.null), rows)))
  if (!nrow(out)) empty else out
}

#' Serialise extracted result tables as a structured statistical-output document
#'
#' Builds a complete statistical-output document from the result tables of ONE
#' `.jasp`/`.omv` file or executed R script: one document per source file, with
#' an `analyses` array (one element per result table) each carrying a
#' `results` array (one element per result row) of STATO-typed statistic values.
#' This is a metacheck-native schema — a flat,
#' self-describing document in the character of OSD/DDI-Lifecycle/Psych-DS —
#' not a repurposing of an unrelated external standard's vocabulary; there is
#' no external schema this validates against.
#'
#' The document holds the rows of [stat_results_long()], put back under their
#' table and row: the same values, with the same `result_id`, name and type.
#' A table or column that [stat_results_long()] leaves out (a chart, a listing
#' of numbered data rows, a column without a header) is not in the document
#' either.
#'
#' @param tables the list returned by [read_stat_tables()] or [read_r_output()]
#' @param paper_id paper id / DOI, recorded on the document
#' @param source_file basename of the originating `.jasp`/`.omv`, or the R
#'   script name for run-R output, recorded as `source_file` and used to derive
#'   `source_format` and the `result_id` prefix (see below)
#'
#' @returns a list ready to serialise with `jsonlite::toJSON(auto_unbox =
#'   TRUE)`, with elements `schema`, `schema_version`, `paper_id`,
#'   `source_file`, `source_format`, and `analyses` (a list of `list(analysis,
#'   table_title, results)`, one per table, where each result is one row of
#'   the table: `list(result_id, test_id, row_label, values)`). `values` is a
#'   named list with one element per value of that row, each a
#'   `list(result_id, statistic, value, value_text, stato_label, stato_iri)`.
#'   Of these, `result_id`, `statistic`, `stato_label` and `stato_iri` are the
#'   columns of the same name in [stat_results_long()] and `value_text` is its
#'   column `value`; `value` is that text as a number when it is one, and the
#'   text otherwise (`"< .001"`, `"Inf"`). `stato_iri` is `""` for a statistic
#'   without a class, and `stato_label` is then the statistic's name. Each
#'   value is named by the last part of its `result_id` (`t`, `df_df1`, or
#'   `estimate_2` for the second of two columns with the header "Estimate").
#'   The `result_id` of a result (a row) is the start that the `result_id`s of
#'   its values share. `NULL` when there are no tables or
#'   [stat_results_long()] has no rows for them.
#' @export
#' @examples
#' out <- utils::capture.output(t.test(extra ~ group, data = sleep))
#' doc <- stat_output_json(read_r_output(out), paper_id = "demo")
#' names(doc)
stat_output_json <- function(tables, paper_id = "metacheck",
                            source_file = NA_character_) {
  if (is.null(tables) || length(tables) == 0) return(NULL)
  source_format <- if (grepl("\\.omv$", source_file %||% "", ignore.case = TRUE))
    "jamovi" else if (grepl("\\.jasp$", source_file %||% "", ignore.case = TRUE))
    "JASP" else if (grepl("\\.spv$", source_file %||% "", ignore.case = TRUE))
    "SPSS" else if (grepl("\\.smcl$", source_file %||% "", ignore.case = TRUE))
    "Stata" else if (grepl("\\.out$", source_file %||% "", ignore.case = TRUE))
    "Mplus" else if (grepl("\\.[rR]$", source_file %||% "", ignore.case = TRUE))
    "R" else "unknown"

  # The values are the rows of stat_results_long(), so this document and the
  # long table hold the same results under the same ids. An earlier form read
  # the tables a second time with rules of its own, and the two differed: no
  # name or type for an .spv value, a row-number listing kept, one of two
  # columns with the same header lost (S-14).
  cells <- .stat_results_cells(tables, paper_id, source_file)
  if (!nrow(cells)) return(NULL)
  base_ids <- .stat_result_ids(tables, source_file)

  analyses <- lapply(unique(cells$table_no), function(ti) {
    in_table <- cells[cells$table_no == ti, , drop = FALSE]
    results <- lapply(unique(in_table$row_no), function(ri) {
      in_row <- in_table[in_table$row_no == ri, , drop = FALSE]
      # the id of the row: every value's result_id begins with it
      row_id <- .stat_sanitize_id(paste0(base_ids[[ti]], "_r", ri))
      values <- lapply(seq_len(nrow(in_row)), function(i) {
        val <- in_row$value[[i]]
        num <- suppressWarnings(as.numeric(val))
        list(result_id = in_row$result_id[[i]],
             statistic = in_row$statistic[[i]],
             # Keep the number when finite; otherwise keep the string as
             # written. JSON has no Inf/NaN, and JASP/jamovi emit "Inf",
             # "< .001", "NaN" etc. as display strings — those stay strings.
             value = if (is.na(num) || !is.finite(num)) val else num,
             # the value as the output wrote it ("0.050", not 0.05), which is
             # what the long table holds and the comparison with the paper reads
             value_text = val,
             stato_label = in_row$stato_label[[i]],
             stato_iri = in_row$stato_iri[[i]])
      })
      # Each value is named by the part of its result_id after the row's id
      # ("t", "df_df1", "estimate_2"), which differs between the values of
      # one row; a value without such a part (a column without a header) is
      # named "v".
      keys <- substring(in_row$result_id, nchar(row_id) + 2L)
      keys[!startsWith(in_row$result_id, paste0(row_id, "_")) | !nzchar(keys)] <- "v"
      names(values) <- make.unique(keys, sep = "_")
      list(
        result_id = row_id,
        # Which ANALYSIS this result belongs to. Results sharing a test_id were
        # produced by one analysis and are reported together in a paper — a
        # regression's F-test, coefficients and R² live in three separate JASP
        # tables but one sentence. See .stat_test_id().
        test_id = in_row$test_id[[1]],
        row_label = in_row$row_label[[1]],
        values = values)
    })
    list(
      analysis = in_table$analysis[[1]],
      table_title = in_table$table_title[[1]],
      results = results)
  })
  if (!length(analyses)) return(NULL)

  list(
    schema = "metacheck-statistical-output",
    schema_version = "1.0",
    paper_id = paper_id,
    source_file = source_file,
    source_format = source_format,
    analyses = analyses)
}

#' Validate a statistical-output document's native shape
#'
#' Checks that a [stat_output_json()] document has the required top-level
#' fields, that `analyses` is a list of `list(analysis, results)`, and that
#' every result carries a `result_id` and a non-empty `values` object whose
#' entries each have a `value`. This is a native structural check, not an
#' executed external JSON Schema — there is no external standard this document
#' conforms to, by design (see the file header comment). Mirrors
#' `behaverse_validate()`'s and `psychds-validate.R`'s hand-rolled approach.
#'
#' @param doc a statistical-output document as an R list (as from
#'   [stat_output_json()]), or a length-1 character path / JSON string to parse
#'   first.
#'
#' @returns a list with `valid` (`TRUE` when no issues), `issues` (a character
#'   vector of problem descriptions), and `summary` (`n_errors`, `n_analyses`,
#'   `n_results`).
#' @export
#' @examples
#' out <- utils::capture.output(t.test(extra ~ group, data = sleep))
#' doc <- stat_output_json(read_r_output(out), paper_id = "demo")
#' stat_output_validate(doc)$valid
stat_output_validate <- function(doc) {
  if (is.character(doc) && length(doc) == 1L) {
    # a JSON string as it is: fromJSON() cannot read a text connection
    # ("can only read from a binary connection"), so every JSON string was
    # "not valid JSON" (U136)
    src <- doc
    parsed <- tryCatch(jsonlite::fromJSON(src, simplifyVector = FALSE),
                       error = function(e) NULL)
    if (is.null(parsed))
      return(list(valid = FALSE, issues = "Input is not valid JSON.",
                  summary = list(n_errors = 1L, n_analyses = 0L, n_results = 0L)))
    doc <- parsed
  }

  issues <- character(0)
  add <- function(msg) issues <<- c(issues, msg)

  required_top <- c("schema", "schema_version", "paper_id", "source_file",
                    "source_format", "analyses")
  missing_top <- setdiff(required_top, names(doc %||% list()))
  if (length(missing_top))
    add(sprintf("Document missing top-level field%s: %s.",
                plural(length(missing_top)), paste(missing_top, collapse = ", ")))

  analyses <- doc$analyses %||% list()
  if (!is.list(analyses))
    add("`analyses` must be a list.")

  n_results <- 0L
  for (a in analyses) {
    if (is.null(a$analysis))
      add("An analysis entry is missing `analysis`.")
    results <- a$results %||% list()
    if (!is.list(results) || !length(results)) {
      add("An analysis entry has no `results`.")
      next
    }
    for (r in results) {
      n_results <- n_results + 1L
      if (is.null(r$result_id) || !nzchar(r$result_id %||% ""))
        add("A result is missing `result_id`.")
      values <- r$values %||% list()
      if (!is.list(values) || !length(values)) {
        add(sprintf("Result \"%s\" has no `values`.", r$result_id %||% "?"))
        next
      }
      for (vn in names(values)) {
        if (is.null(values[[vn]]$value))
          add(sprintf("Result \"%s\": value \"%s\" is missing `value`.",
                      r$result_id %||% "?", vn))
      }
    }
  }

  list(valid = !length(issues), issues = issues,
       summary = list(n_errors = length(issues), n_analyses = length(analyses),
                      n_results = n_results))
}

#' Write extracted statistical output to a dedicated folder
#'
#' Writes `reproducibility_check`'s accumulated `stat_output` (one element per
#' source file: JASP/jamovi files via [read_stat_tables()], executed R scripts
#' via [read_r_output()]) to `<root>/statistical_output/`, a folder sibling to
#' the materialised `data/` — so the extracted statistics sit alongside the data
#' and code that produced them. Two views are written from the SAME extraction:
#' one combined `results_long.csv` (every source file's [stat_results_long()]
#' rows stacked, one row per extracted statistic, easiest to load and filter),
#' and one `<codename>.statistical_output.json` per source file (its
#' [stat_output_json()] document). Called from inside `reproducibility_check`
#' itself (not from the later psychds/scienceverse conversion step), so the
#' folder exists at the same point in the pipeline the data/code files do.
#'
#' @param stat_output a list as accumulated by `reproducibility_check` — each
#'   element a list with `file` (source file name), `json`
#'   ([stat_output_json()]'s document), and `long` ([stat_results_long()]'s
#'   table)
#' @param root the materialised layout root (the same directory `data/` is
#'   copied into); `statistical_output/` is created under it
#'
#' @returns the path to `statistical_output/`, invisibly, or `NULL` (nothing
#'   written) when `stat_output` is empty or carries no rows/documents.
#' @export
#' @examples
#' out <- utils::capture.output(t.test(extra ~ group, data = sleep))
#' tables <- read_r_output(out, source_label = "analysis.R")
#' so <- list(list(file = "analysis.R",
#'                 json = stat_output_json(tables, source_file = "analysis.R"),
#'                 long = stat_results_long(tables, source_file = "analysis.R")))
#' dir <- stat_output_write(so, file.path(tempdir(), "stat_demo"))
#' list.files(dir)
stat_output_write <- function(stat_output, root) {
  if (is.null(stat_output) || !length(stat_output)) return(invisible(NULL))

  longs <- Filter(function(s) is.data.frame(s$long) && nrow(s$long) > 0,
                  stat_output)
  jsons <- Filter(function(s) !is.null(s$json), stat_output)
  if (!length(longs) && !length(jsons)) return(invisible(NULL))

  out_dir <- file.path(root, "statistical_output")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  if (length(longs)) {
    combined <- dplyr::bind_rows(lapply(longs, `[[`, "long"))
    utils::write.csv(combined, file.path(out_dir, "results_long.csv"),
                     row.names = FALSE, na = "")
  }

  for (s in jsons) {
    fn <- sub("[.][^.]+$", "", basename(s$file %||% "result"))
    json_path <- file.path(out_dir, paste0(fn, ".statistical_output.json"))
    # digits = NA means "use R's full double precision", NOT jsonlite's default
    # of 4 SIGNIFICANT digits — which silently rounded p = 1.736e-05 to 0 and
    # a t of -4.48010443545641 to -4.4801. Rounding here would throw away the
    # exact values the object-capture path exists to preserve, and a p-value
    # written as 0 is not a rounding error but a wrong number.
    writeLines(jsonlite::toJSON(s$json, auto_unbox = TRUE, pretty = TRUE,
                                null = "null", digits = NA), json_path)
  }

  invisible(out_dir)
}
