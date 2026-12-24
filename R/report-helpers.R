#' Set or get the report type
#'
#' Controls two independent things about how [report()]/[report_repository()]
#' build a report:
#' * **rendering mechanics** -- a full, interactive HTML report (light/dark
#'   theme toggle, sortable/paginated JavaScript tables, tabbed sections) vs.
#'   a "simple" static report with none of that -- plain tables, stacked
#'   headings instead of tabs, a single theme, no inline `<script>` content.
#'   Email clients and mail scanners routinely flag the embedded JavaScript a
#'   full report carries (even though it is inert without a browser), so a
#'   "simple" report type is the setting to use before emailing a report.
#' * **content amount** -- every module's full detail vs. only the modules
#'   flagged red/yellow/fail (i.e. what needs attention), with just their
#'   one-line summary and no expandable detail, "How It Works" callout, or
#'   validation note. This is the "brief" setting, for getting to "what to
#'   improve" as fast as possible.
#'
#' These two axes combine into four values: `"full"` (default), `"brief"`,
#' `"simple"`, and `"simple_brief"`. [report_table()] and any module building
#' tabbed output (e.g. `data_check`'s per-file table tabset) check this
#' setting themselves, since they build their markdown/HTML while a module
#' runs -- before [report()] ever selects a template.
#'
#' A fifth value, `"checklist"`, lays the report out by check instead of by
#' module: every check of every module is sorted into to fix, to check,
#' decide by hand, for information, fine and not applicable, and each check
#' that needs work says what was found and what to do on separate lines. It is
#' rendered like `"simple"` (static, no JavaScript), in the colours and font
#' of metacheck's website. A module gives its checks as a `checks` data frame
#' in its output, one row per check, with the columns:
#' * `status`: `"fix"`, `"improve"`, `"decide"` (decide by hand), `"info"`,
#'   `"fine"` or `"na"` (not applicable)
#' * `title`: the name of the check
#' * `found`: what was found (markdown)
#' * `todo`: what to do (markdown)
#' * and optionally `why` and `note` (markdown), `section` (a label shown
#'   next to the title), and `details` (markdown, for example a
#'   [scroll_table()]) with `details_title` (the line that unfolds it)
#'
#' A module without `checks` is shown as one check: its traffic light gives
#' the result (red: to fix, yellow: to check, green: fine), its summary text
#' what was found, and its report the folded details. A module can also give
#' `intro` (a paragraph shown at the top) and `logo` (the path of an image
#' shown next to metacheck's logo). A module that gives `checklist_section`
#' (markdown) gets a section of its own, under its title, after the results
#' and before "More detail", with its report folded at the end; its check
#' then links to that section instead of folding the report.
#' `reproducibility_check` gives one when it ran the code. When
#' `data_check` or `repo_check` ran, the repository's file tree follows in a
#' section "Files in the repository", shown open; `data_check`'s folded
#' report then leaves the tree out.
#'
#' @param report_type if one of `"full"`, `"brief"`, `"simple"`,
#'   `"simple_brief"` or `"checklist"`, sets the report type; `NULL` (the
#'   default) returns the current setting without changing it
#'
#' @returns the current option value
#' @export
#'
#' @examples
#' report_type()
#' report_type("simple")
#' report_type("brief")
#' report_type("simple_brief")
#' report_type("checklist")
#' report_type("full")
report_type <- function(report_type = NULL) {
  if (is.null(report_type)) {
    return(getOption("metacheck.report_type", "full"))
  }

  report_type <- tolower(report_type[[1]])
  if (!report_type %in% c("full", "brief", "simple", "simple_brief", "checklist")) {
    stop("Set report_type with 'full', 'brief', 'simple', 'simple_brief', or 'checklist'",
      call. = FALSE)
  }

  options(metacheck.report_type = report_type)
  invisible(getOption("metacheck.report_type"))
}

# Whether a report_type value uses static, JS-free rendering (plain Pandoc via
# rmarkdown::render(), not Quarto) -- true for "simple", "simple_brief" and
# "checklist".
.report_is_static <- function(report_type) {
  report_type %in% c("simple", "simple_brief", "checklist")
}

# The files that get their own table in a report's per-file set of tables
# (data_check's data previews and descriptives, codebook_check's column
# documentation): at most getOption("metacheck.report_max_file_tabs", 20)
# files, in their order, so the report's size does not grow with the number of
# files in a deposit. Without a limit, a deposit with 1,190 data files gave a
# report of 2,398 tables (81 MB of markdown) that pandoc could not turn into
# HTML within an hour. The module's output still has every file. Returns the
# files to show, with attribute "note": the line telling the reader that only
# part is shown (NULL when all are shown).
.report_file_tabs <- function(files) {
  n_max <- .report_limit_option("metacheck.report_max_file_tabs", 20L)
  shown <- utils::head(files, n_max)
  attr(shown, "note") <- if (length(files) > n_max) {
    sprintf("*Showing the first %d of %d files.*", n_max, length(files))
  }
  shown
}

# A whole number from a report setting, or `default` when the setting is not
# one number of at least 1.
.report_limit_option <- function(name, default) {
  .report_limit(getOption(name, default), default)
}

.report_limit <- function(n, default) {
  n <- suppressWarnings(as.integer(n))
  if (length(n) != 1 || is.na(n) || n < 1L) n <- default
  n
}

# Truncate an HTML-formatted or entity-containing cell to at most `max_chars`
# visible characters without slicing inside a recognised tag or HTML entity,
# closing any open formatting tags before appending the ellipsis. Literal
# comparisons such as "p < .05 and q > 2" are treated as plain text, not tags.
# Returns list(text, cut).
.report_cut_html <- function(s, max_chars) {
  # match only genuine HTML tags, not arbitrary "<...>" comparisons
  m <- gregexpr("</?[A-Za-z][A-Za-z0-9:-]*(?:\\s[^<>]*)?/?>", s, perl = TRUE)
  tags <- regmatches(s, m)[[1]]
  texts <- regmatches(s, m, invert = TRUE)[[1]]
  void_tags <- c("br", "hr", "img", "wbr")
  out <- character()
  stack <- character()
  vis <- 0L
  cut <- FALSE

  for (i in seq_along(texts)) {
    txt <- texts[[i]]
    if (nzchar(txt)) {
      # count decoded entities (&amp;, &lt;, ...) as 1 visible char, never split one
      em <- gregexpr("&(?:#[0-9]+|#x[0-9A-Fa-f]+|[A-Za-z][A-Za-z0-9]+);", txt, perl = TRUE)
      ents <- regmatches(txt, em)[[1]]
      plains <- regmatches(txt, em, invert = TRUE)[[1]]
      for (k in seq_along(plains)) {
        p <- plains[[k]]
        np <- nchar(p, type = "chars")
        if (vis + np > max_chars) {
          keep <- max_chars - vis
          if (keep > 0L) out <- c(out, substr(p, 1L, keep))
          vis <- max_chars
          cut <- TRUE
          break
        }
        if (np > 0L) {
          out <- c(out, p)
          vis <- vis + np
        }
        if (k <= length(ents)) {
          if (vis + 1L > max_chars) {
            cut <- TRUE
            break
          }
          out <- c(out, ents[[k]])
          vis <- vis + 1L
        }
      }
      if (cut) break
    }
    if (i <= length(tags)) {
      tg <- tags[[i]]
      out <- c(out, tg)
      if (grepl("^</", tg)) {
        nm <- tolower(sub("^</\\s*([A-Za-z][A-Za-z0-9:-]*).*", "\\1", tg))
        hit <- which(stack == nm)
        if (length(hit)) stack <- stack[-utils::tail(hit, 1L)]
      } else if (!grepl("/>$", tg)) {
        nm <- tolower(sub("^<\\s*([A-Za-z][A-Za-z0-9:-]*).*", "\\1", tg))
        if (!nm %in% void_tags) stack <- c(stack, nm)
      }
    }
  }
  if (!cut) return(list(text = s, cut = FALSE))
  close_tags <- if (length(stack)) paste0("</", rev(stack), ">", collapse = "") else ""
  list(text = paste0(paste(out, collapse = ""), "\u2026", close_tags), cut = TRUE)
}

# What a report shows of a table that scroll_table() writes into a report: at
# most getOption("metacheck.report_max_rows", 100) rows and
# getOption("metacheck.report_max_cols", 100) columns, and each text cell cut
# to getOption("metacheck.report_max_cell_chars", 300) characters followed by
# "...", so a report's size does not grow with the size of a deposit's files.
# A data preview of 100 rows by 1,190 columns, a list of 13,562 codebook
# variables and survey answers of several thousand characters per cell gave
# reports of 15 to 25 MB of markdown that could not be turned into HTML within
# the server's 15 minutes (PsyArXiv, November 2026). A cell holding a link
# (<a ...>) is left whole, as a cut link breaks the page. `max_chars` gives a
# table a number of its own (Inf: no text is cut), for text the reader needs
# in full, such as power's paragraphs (#936); one that is not a number of at
# least 1 is not used. Only the report is
# shortened: the module's own output keeps every row, column and character.
# The brief report's to-do list reads its tables back from the report text
# (.report_extract_tables()), so it lists at most this many rows per table.
# Returns list(table, note): note is the line telling the reader what is left
# out, or NULL when the table is shown whole.
.report_table_limits <- function(table, max_chars = NULL) {
  max_rows  <- .report_limit_option("metacheck.report_max_rows", 100L)
  max_cols  <- .report_limit_option("metacheck.report_max_cols", 100L)
  if (!identical(max_chars, Inf)) {
    max_chars <- .report_limit(
      max_chars, .report_limit_option("metacheck.report_max_cell_chars", 300L))
  }
  n_rows <- nrow(table)
  n_cols <- ncol(table)
  # the names are put back as they were: subsetting a data frame makes blank
  # and repeated column names unique, which scroll_table() keeps (U131)
  nm <- names(table)
  if (n_cols > max_cols) {
    table <- table[, seq_len(max_cols), drop = FALSE]
    nm <- nm[seq_len(max_cols)]
  }
  if (n_rows > max_rows) table <- utils::head(table, max_rows)
  if (!identical(names(table), nm)) names(table) <- nm

  cut <- FALSE
  html_or_ent <- "<(del|ins|b|i|em|strong|span|code|br|sub|sup)\\b|&(?:#[0-9]+|#x[0-9A-Fa-f]+|[A-Za-z][A-Za-z0-9]+);"
  # the cells as they were, so that a long cell is cut around the text of
  # another cell of its row (.report_cut_cell()), also when that cell was cut
  text_cols <- which(vapply(table, function(x) is.character(x) || is.factor(x), logical(1)))
  uncut <- lapply(table[text_cols], as.character)
  for (j in text_cols) {
    x <- as.character(table[[j]])
    # NA for a text that is not valid in its encoding: left as it is
    len <- suppressWarnings(nchar(x, type = "chars", allowNA = TRUE))
    has_link <- !is.na(x) & grepl("<a\\b", x, ignore.case = TRUE, perl = TRUE, useBytes = TRUE)
    # a cell with other HTML or an entity is cut by .report_cut_html(), which
    # closes the tags it leaves open
    has_html <- !is.na(x) & !has_link &
      grepl(html_or_ent, x, ignore.case = TRUE, perl = TRUE, useBytes = TRUE)
    long_plain <- !is.na(len) & len > max_chars & !has_link & !has_html
    if (any(long_plain)) {
      others <- uncut[text_cols != j]
      for (i in which(long_plain)) {
        keys <- vapply(others, function(o) o[i], character(1))
        x[i] <- .report_cut_cell(x[i], keys, max_chars)
      }
      cut <- TRUE
    }
    long_html <- which(!is.na(len) & len > max_chars & has_html)
    if (length(long_html)) {
      for (k in long_html) {
        res <- .report_cut_html(x[[k]], max_chars)
        if (res$cut) {
          x[[k]] <- res$text
          cut <- TRUE
        }
      }
    }
    if (any(long_plain) || length(long_html)) table[[j]] <- x
  }

  shown <- c(
    if (n_rows > max_rows) sprintf("the first %d of %d rows", max_rows, n_rows),
    if (n_cols > max_cols) sprintf("the first %d of %d columns", max_cols, n_cols)
  )
  note <- c(
    if (length(shown)) paste0("Showing ", paste(shown, collapse = " and "), "."),
    if (cut) sprintf("Cells longer than %d characters are cut (\u2026).", max_chars)
  )
  list(table = table,
       note = if (length(note)) paste0("*", paste(note, collapse = " "), "*"))
}

# A cell longer than `max_chars`, cut to `max_chars` characters. When the
# text of another cell of its row (`keys`: such as the p-value next to the
# sentence it was found in) occurs in the cell, but not within its first
# `max_chars` characters, the characters around that text are kept, so the
# report shows what the module found (#846); "\u2026" marks each end that was
# cut. A key of fewer than 3 characters, or not shorter than the cell, is not
# looked for. Otherwise the cell keeps its first `max_chars` characters.
.report_cut_cell <- function(x, keys, max_chars) {
  len <- nchar(x, type = "chars")
  keys <- trimws(keys[!is.na(keys)])
  klen <- suppressWarnings(nchar(keys, type = "chars", allowNA = TRUE))
  keys <- keys[!is.na(klen) & klen >= 3 & klen < len]
  for (k in keys) {
    at <- suppressWarnings(regexpr(k, x, fixed = TRUE))
    if (is.na(at) || at < 1) next
    kl <- nchar(k, type = "chars")
    # shown already by the usual cut
    if (at + kl - 1L <= max_chars) break
    from <- max(1L, at - (max_chars - min(kl, max_chars)) %/% 2L)
    to <- min(len, from + max_chars - 1L)
    from <- max(1L, to - max_chars + 1L)
    return(paste0(if (from > 1L) "\u2026", substr(x, from, to), if (to < len) "\u2026"))
  }
  paste0(substr(x, 1L, max_chars), "\u2026")
}

# Whether a report_type value shows only flagged modules (red/yellow/fail)
# with summary text only, skipping full detail -- true for "brief" and
# "simple_brief".
.report_is_brief <- function(report_type) {
  report_type %in% c("brief", "simple_brief")
}

# Brief mode's to-do list needs the SPECIFIC thing to fix (e.g. the exact
# sentence an effect was called "marginally significant" in, or the exact
# imprecise p-value found) -- summary_text alone only says a module found
# something wrong, never what/where. No module returns that detail as a
# separate, standardised field (confirmed: each module's "flagged rows"
# table -- report_table, zero_table, report_table_absolute, etc. -- is a
# local variable inside the module's own code, filtered and labelled
# ad hoc, never part of its returned list), so modules are not changed.
# Instead, this reaches into module_output$report, which scroll_table()
# already builds as one or more `​```{r}` chunks per flagged table, each
# embedding that exact data frame as literal, deparsed R source (`table <-
# structure(list(...))`) for later evaluation by rmarkdown/Quarto. Since
# that source was produced by deparse() of a plain data frame inside this
# same package (never user-authored code), parsing effectively reduces to
# an inert, read-only expression -- there is no path for it to run anything
# other than reconstruct that data frame -- so evaluating it here to pull
# the data back out, instead of waiting for a later Pandoc render, is safe.
# Every module's flagged table lists one row per issue with at least one
# descriptive column (named differently per module -- "Text", "Sentence",
# "Reference", "File name", ...), so rather than guess which column is "the"
# text, every column of a row becomes one "Header: value" clause, joined
# into a single bullet -- a generic rendering that needs no per-module
# column-name convention.
# A module's flagged tables are often split across more than one
# scroll_table() call that describe the SAME rows from different angles --
# e.g. power.R emits info_table (one row per power analysis, with a
# power_type status column) and text_table (the same power_id, with the
# actual matched sentence) as two separate tables rather than one. Grouping
# each in isolation (as .report_group_table() does) would show the status
# counts with no sentence to back them up. This merges tables pairwise
# before grouping, two different ways depending on their shape:
#  - same columns (e.g. codebook_check's per-file tabset repeating an
#    identical-shaped table once per file) -> stacked into one table, so
#    the same issue repeated across files is counted once instead of once
#    per file;
#  - different columns sharing exactly one column name with mostly-matching
#    values (e.g. power.R's shared `power_id`) -> joined on that column, so
#    a status column from one table and the evidence text from another end
#    up on the same row.
# Tables that match neither case stay separate and are grouped on their own.
.report_merge_tables <- function(tbls) {
  if (length(tbls) <= 1) return(tbls)

  merged <- list(tbls[[1]])
  for (tbl in tbls[-1]) {
    last <- merged[[length(merged)]]
    if (identical(names(tbl), names(last))) {
      merged[[length(merged)]] <- rbind(last, tbl)
      next
    }

    shared <- intersect(names(tbl), names(last))
    if (length(shared) == 1) {
      key <- shared[[1]]
      # power.R's own power_id is int in one table, chr in the other --
      # coerce both sides to character so the join can match on value
      # rather than failing silently on a type mismatch.
      last[[key]] <- as.character(last[[key]])
      tbl[[key]] <- as.character(tbl[[key]])
      # a paragraph with several power analyses is one row of power.R's second
      # table ("1;2"); here each analysis gets its paragraph
      if (key == "power_id") {
        ids <- strsplit(tbl[[key]], ";", fixed = TRUE)
        tbl <- tbl[rep(seq_along(ids), lengths(ids)), , drop = FALSE]
        tbl[[key]] <- unlist(ids)
      }
      joined <- tryCatch(merge(last, tbl, by = key, all = TRUE),
                         error = \(e) NULL)
      if (!is.null(joined)) {
        merged[[length(merged)]] <- joined
        next
      }
    }

    merged[[length(merged) + 1]] <- tbl
  }
  merged
}

# Turns one flagged table into one bullet per distinct issue, instead of one
# bullet per row -- e.g. power.R's info_table lists one row per detected
# power analysis with a `power_type` column repeating "unknown" 3 times;
# the old row-per-bullet rendering showed that 3 times verbatim rather than
# once, as "2 items: power_type: unknown". No module marks which of its
# columns is "the issue" vs. "which row this is", so this guesses from each
# column's own shape: a column whose non-NA values repeat (fewer distinct
# values than rows) is treated as a status/issue column worth grouping and
# counting; an all-NA column is dropped outright (no information);
# everything else (every value distinct -- e.g. the matched sentence, a
# file name, a DOI) is treated as supporting evidence and quoted back for
# the group, per the user's own request to show the actual flagged
# sentence(s) a count refers to, not just the count.
.report_group_table <- function(tbl, max_quotes = 3L) {
  n <- nrow(tbl)
  if (n == 0) return(character(0))

  is_status_col <- vapply(tbl, \(col) {
    non_na <- col[!is.na(col) & nzchar(as.character(col))]
    length(non_na) > 0 && length(unique(non_na)) < n
  }, logical(1))
  all_na_col <- vapply(tbl, \(col) all(is.na(col) | !nzchar(as.character(col))),
                       logical(1))
  status_cols <- names(tbl)[is_status_col & !all_na_col]
  context_cols <- names(tbl)[!is_status_col & !all_na_col]
  # A bookkeeping id column (power_id, bib_id, row_id, ...) is neither a
  # status worth counting (it's different for every row, by definition)
  # nor evidence worth quoting (it names a row, not a fact about it) -- the
  # column that joined the two tables together in the first place (see
  # .report_merge_tables()) still ends up here otherwise, read right back
  # out as a stray "1 -- " glued onto the quoted sentence.
  is_id_col <- grepl("(^|_)id$", context_cols, ignore.case = TRUE)
  context_cols <- context_cols[!is_id_col]

  if (length(status_cols) == 0) {
    # No column repeats -- every row is its own distinct issue (e.g. each
    # row names a different missing file, or a different incoherent
    # reference) -- fall back to one bullet per row, same as before.
    return(apply(tbl, 1, \(row) {
      clauses <- ifelse(nzchar(names(row)),
                        sprintf("**%s:** %s", names(row), row),
                        row)
      sprintf("- %s", paste(clauses, collapse = " -- "))
    }))
  }

  group_key <- do.call(paste, c(tbl[status_cols], sep = "\u001f"))
  groups <- split(seq_len(n), group_key)

  vapply(groups, \(rows) {
    g_n <- length(rows)
    status_vals <- tbl[rows[1], status_cols, drop = FALSE]
    status_text <- sprintf("**%s:** %s", status_cols, status_vals) |>
      paste(collapse = ", ")
    bullet <- sprintf("- %d item%s: %s", g_n, if (g_n == 1) "" else "s",
                      status_text)

    if (length(context_cols) == 0) return(bullet)

    quote_rows <- utils::head(rows, max_quotes)
    quotes <- apply(tbl[quote_rows, context_cols, drop = FALSE], 1, \(row) {
      paste(row, collapse = " -- ")
    })
    quotes <- sprintf("  > %s", quotes)
    if (g_n > max_quotes) {
      quotes <- c(quotes, sprintf("  > ...and %d more.", g_n - max_quotes))
    }

    verb <- if (length(quote_rows) == 1) "sentence" else "sentences"
    paste(c(bullet,
           sprintf("  These issues were observed in the following %s:", verb),
           quotes),
         collapse = "\n")
  }, character(1), USE.NAMES = FALSE)
}

# Named, per-module exceptions for a column whose values are not uniformly
# "a status worth reporting" -- most status columns are (every distinct
# value is something to flag, e.g. codebook_check's `Status: unlabelled`),
# but power.R's `power_type` is a classification, not a verdict:
#  - without an LLM (regex mode), a power analysis is classified as
#    "apriori"/"sensitivity"/"posthoc"/"compromise" just as often as the
#    classification fails ("unknown") -- only "unknown" is an actual
#    problem;
#  - with an LLM, power.R additionally tries to extract every one of
#    power.R's own `llm_cols` (statistical_test, sample_size, alpha_level,
#    power, effect_size, effect_size_metric, software, as well as
#    power_type again) from the text -- here a row's issue is whichever of
#    those came back NA, or a power_type of "unknown".
# There is no data in the table itself that marks either case (regex
# mode's values are all equally plain strings; LLM mode's NAs look like any
# other missing value), so this is named here instead. Checked against
# `module` (the module's own file/function name, e.g. "power"), not the
# table's shape, since nothing about the table itself distinguishes this
# case from an ordinary status column.
.report_table_filters <- list(
  power = function(tbl) {
    # the report shows whole paragraphs (#936), this list the start of each
    tbl <- .report_table_limits(tbl)$table

    llm_cols <- c("power_type", "statistical_test", "sample_size",
                  "alpha_level", "power", "effect_size",
                  "effect_size_metric", "software")
    present <- intersect(llm_cols, names(tbl))
    if (length(present) == 0) return(tbl)

    if (setequal(present, "power_type")) {
      # Regex mode: power_type is the only llm_cols member present, and its
      # value is a classification label, not a missingness signal -- only
      # "unknown" (classification failed) is an issue.
      # drop = FALSE: a table with power_type as its only column (the report's
      # tables are read back as data frames, not tibbles) would become a vector
      return(tbl[is.na(tbl$power_type) | tbl$power_type == "unknown", , drop = FALSE])
    }

    # LLM mode: any of these columns being NA for a row is the issue,
    # regardless of which one(s), and so is an unknown type. Rows without
    # either had every essential detail and are not a to-do item.
    has_na <- Reduce(`|`, lapply(tbl[present], is.na)) | tbl[["power_type"]] %in% "unknown"
    tbl[has_na, , drop = FALSE]
  },
  # bib_id is empty for a citation without an entry and contents for an entry
  # without a citation: neither is a status, but both were shown as "NA". Rows
  # are grouped by type, and a citation is shown before its sentence. A row
  # without a type is a reference that could not be checked (merged in from the
  # second table), which is nothing to correct.
  ref_consistency = function(tbl) {
    tbl <- tbl[!is.na(tbl$type), , drop = FALSE]
    shown <- tbl[["reference or sentence"]]
    cited <- ifelse(is.na(tbl$contents), "", sprintf("\"%s\"", tbl$contents))
    shown <- ifelse(is.na(shown), cited, paste0(cited, ifelse(nzchar(cited), " in: ", ""), shown))
    unique(data.frame(type = tbl$type, "reference or sentence" = shown, check.names = FALSE))
  }
)

# Extracts every scroll_table()-embedded data frame from a module's report
# text, in order, with no merging or filtering -- the raw material both
# the generic pipeline (.report_merge_tables()/.report_group_table()) and
# a per-module renderer (.report_module_bullets) start from.
# Supports both standalone ```{=html} tables (D75) and legacy ```{r} chunks.
.report_extract_html_table <- function(html_block) {
  if (!grepl("<table\\b", html_block, perl = TRUE)) return(NULL)
  doc <- tryCatch(
    xml2::read_html(paste0(
      '<!DOCTYPE html><html><head><meta charset="UTF-8"></head><body>',
      html_block,
      "</body></html>"
    )),
    error = \(e) NULL
  )
  if (is.null(doc)) return(NULL)
  tbl_node <- xml2::xml_find_first(doc, ".//table")
  if (inherits(tbl_node, "xml_missing")) return(NULL)

  escaped <- identical(xml2::xml_attr(tbl_node, "data-escape"), "1")
  ths <- xml2::xml_find_all(tbl_node, ".//thead/tr/th")
  col_names <- vapply(ths, xml2::xml_text, character(1L))
  trs <- xml2::xml_find_all(tbl_node, ".//tbody/tr")
  nr <- length(trs)
  nc <- length(col_names)
  if (nr == 0L || nc == 0L) return(NULL)

  tds <- xml2::xml_find_all(tbl_node, ".//tbody/tr/td")
  if (length(tds) != nr * nc) return(NULL)

  na_attr <- xml2::xml_attr(tds, "data-na")
  na_mask <- !is.na(na_attr) & na_attr == "1"

  if (escaped) {
    vals <- xml2::xml_text(tds)
  } else {
    has_elem <- xml2::xml_find_lgl(tds, "boolean(*)")
    vals <- character(length(tds))
    plain_idx <- which(!has_elem & !na_mask)
    if (length(plain_idx)) {
      vals[plain_idx] <- xml2::xml_text(tds[plain_idx])
    }
    elem_idx <- which(has_elem & !na_mask)
    for (idx in elem_idx) {
      kids <- xml2::xml_contents(tds[[idx]])
      parts <- vapply(kids, function(ch) {
        if (xml2::xml_type(ch) == "text") {
          xml2::xml_text(ch)
        } else {
          gsub("<br\\s*/?>", "<br>", as.character(ch), perl = TRUE)
        }
      }, character(1L))
      vals[[idx]] <- paste(parts, collapse = "")
    }
  }
  vals[na_mask] <- NA_character_

  mat <- matrix(vals, nrow = nr, ncol = nc, byrow = TRUE)
  cols <- lapply(seq_len(nc), function(j) mat[, j])
  structure(cols, names = col_names, row.names = .set_row_names(nr),
            class = "data.frame")
}

# Only standalone HTML tables (D75) are read. An R chunk of the kind
# scroll_table() wrote before D75 is not run any more (#854): its code came
# from a module's report text, which also holds text quoted from the paper's
# files, and running it ran whatever that text held.
.report_extract_tables <- function(report) {
  html_pat <- "(?s)```\\{=html\\}\\n(.*?)\\n```"

  tbls <- unlist(lapply(report, \(chunk) {
    if (!is.character(chunk) || !nzchar(chunk)) return(NULL)
    m <- gregexpr(html_pat, chunk, perl = TRUE)
    codes <- regmatches(chunk, m)[[1L]]
    if (length(codes) == 0L) return(NULL)

    lapply(codes, \(code) {
      inner <- sub(html_pat, "\\1", code, perl = TRUE)
      .report_extract_html_table(inner)
    })
  }), recursive = FALSE)
  Filter(\(t) is.data.frame(t) && nrow(t) > 0, tbls)
}

# Finds a collapse_section() callout in a module's report text by its
# title (e.g. reproducibility_check's own "Output — <file> (<outcome>)"
# per-script dropdown, holding the real stdout/stderr transcript -- the
# only place that detail lives, never part of any table) and returns its
# body as a plain <details> block instead of the fenced-div callout
# collapse_section() itself always emits. A Quarto/Pandoc "::: {.callout}"
# fenced div is not safe to nest inside an indented markdown list item
# (the same brittleness already noted on module_report()'s own <details>
# choice over a second nested div) -- brief mode's to-do bullets are
# exactly such a list, so the callout's plain-text content is pulled back
# out and re-wrapped in a real HTML container, which nests safely because
# unlike a fenced div, a <details> element does not need a surrounding
# blank line to parse.
.report_find_callout <- function(report, title) {
  # The two ways collapse_section() writes a title: as an attribute (full
  # report) and as a bold line (simple report). The title is searched for as
  # it is written, not as a pattern, so a file name with brackets is found.
  starts <- c(sprintf('title="%s"', title), sprintf("**%s**", title))
  body <- NULL
  for (chunk in report) {
    for (start in starts) {
      at <- regexpr(start, chunk, fixed = TRUE)
      if (at < 0) next
      rest <- substring(chunk, at + nchar(start))
      found <- sub("(?s)^[^\n]*\n\n(.*?)\n\n:::.*$", "\\1", rest, perl = TRUE)
      if (identical(found, rest)) next
      body <- found
      break
    }
    if (!is.null(body)) break
  }
  if (is.null(body)) return(NULL)

  # Once this body sits inside a raw <details> block, it is in CommonMark's
  # "raw HTML block" territory -- markdown syntax inside is not guaranteed
  # to be processed (confirmed live: with two ```` fenced blocks present,
  # Pandoc rendered the first as inline code and partly swallowed the
  # second into a plain paragraph instead of two <pre> blocks). Converted
  # to real HTML here instead of leaving markdown Pandoc may or may not
  # process consistently: a ```` fence becomes <pre>, **bold** becomes
  # <strong>, with the original text HTML-escaped first so a literal "<"/
  # "&" in captured stdout/stderr (e.g. "x < y") cannot be mistaken for a
  # tag.
  if (grepl('<pre class="repro-output">', body, fixed = TRUE)) {
    # Already HTML-escaped inside <pre class="repro-output">...</pre> by
    # .repro_output_pre() (D62); only convert the surrounding **label** headers.
    body <- gsub('<pre class="repro-output">', "<pre>", body, fixed = TRUE)
    body <- gsub("\\*\\*([^*]+)\\*\\*", "<strong>\\1</strong>", body)
  } else {
    body <- .stat_html_escape(body)
    body <- gsub("(?s)````\\n(.*?)\\n````", "<pre>\\1</pre>", body, perl = TRUE)
    body <- gsub("\\*\\*([^*]+)\\*\\*", "<strong>\\1</strong>", body)
  }

  list(
    title = title,
    body  = body
  )
}

# Collapses a code_check "File name" + finding-value table into a NAMED
# list, keyed by file, of that file's deduplicated finding values -- the
# shared first step both .report_file_finding_bullets() (one table at a
# time) and the code_check renderer's cross-table fold (multiple tables,
# combined per file) build on. Splits a single cell that already packs
# several values together (code_check's own convention: multiple matches in
# one file joined with ", " or " | " into one string, e.g. "file.csv,
# file.csv, file.csv" or "/lisa/file.csv | C:/lisa/file.csv") -- the same
# reference is often READ more than once in one file (three separate
# read.csv("file.csv") calls), which repeats code_check's own join exactly
# that many times, so the split values are deduplicated per file rather
# than kept as three identical entries (confirmed against the user's own
# report). `split = FALSE` (currently only code_check's parse error
# messages) keeps finding_col as one unsplit, whitespace-collapsed value
# per row instead: that text is free-form and can itself contain a comma,
# and can itself contain embedded newlines (a multi-line R parser trace,
# e.g. "line:1:1: unexpected invalid token\n1: \n    ^") that would
# otherwise break a bullet out of valid markdown list syntax (confirmed
# against the user's own report: "unexpected invalid token1:  ^").
.report_file_findings_by_file <- function(tbl, file_col, finding_col, split = TRUE) {
  out <- list()
  for (i in seq_len(nrow(tbl))) {
    file <- tbl[[file_col]][i]
    findings <- if (split) {
      tbl[[finding_col]][i] |>
        strsplit("\\s*(,|\\|)\\s*") |>
        _[[1]] |>
        unique()
    } else {
      # scroll_table() (R/report-helpers.R, further down) already turns every
      # real "\n" in a character table cell into a literal "<br>" BEFORE the
      # table is deparsed into the report text -- by the time this function
      # ever sees a parse error message, its line breaks are "<br>"
      # substrings, not "\n" characters, so a plain whitespace collapse alone
      # left them untouched and still visually broke the bullet across lines
      # (confirmed against the user's own report). Both forms are collapsed
      # to a single space here.
      tbl[[finding_col]][i] |>
        gsub("<br\\s*/?>", " ", x = _, ignore.case = TRUE) |>
        gsub("\\s+", " ", x = _) |>
        trimws()
    }
    out[[file]] <- unique(c(out[[file]], findings))
  }
  out
}

# Renders "<kind>: <value(s)> in <file>", one line per file -- `kind` is a
# fixed label naming the check that produced this table (e.g. "missing
# file", "absolute path") -- without it, bullets from different checks are
# indistinguishable once concatenated, since all otherwise read as a bare
# "<value> in <file>" line. Used by code_check's parse-error table, the one
# table that is never folded together with the others (see the module
# renderer's own comment on why).
.report_file_finding_bullets <- function(tbl, file_col, finding_col, kind, split = TRUE) {
  by_file <- .report_file_findings_by_file(tbl, file_col, finding_col, split)
  sprintf("- %s: %s in %s", kind, vapply(by_file, paste, character(1), collapse = ", "),
         names(by_file))
}

# Whole-module renderers, tried before the generic merge/group pipeline
# (.report_merge_tables()/.report_group_table()) rather than alongside it.
# code_check.R emits ~10 scroll_table() calls across the categories in its
# report (Missing Files, Absolute Paths, setwd, install.packages, parse
# errors, plus a wide per-file overview table) -- generically merging
# these (as .report_merge_tables() does for every other module, by
# matching shared column names) joins them all into one wide table keyed
# on "File name", burying the exact "<value> in <file>" rendering the user
# asked for under a dozen unrelated columns most rows don't have. Picking
# out specifically-named tables by their own column names, instead of
# feeding everything through the generic shape-based merge, is what
# actually produces that rendering -- hence a renderer named to the module
# rather than another generic heuristic.
.report_module_bullets <- list(
  code_check = function(module_output) {
    tbls <- .report_extract_tables(module_output$report)

    # Missing-files and absolute-paths findings are folded into ONE bullet
    # per file instead of one bullet per (file, check) pair -- per the
    # user's own request: a file with both problems previously got two
    # separate lines ("missing file: ... in test_script.R" directly
    # followed by "absolute path: ... in test_script.R"), which reads as
    # two unrelated to-dos when it is really one file needing two things
    # fixed. Parse errors stay their OWN bullets, not folded in here: a
    # parse error is prose (a multi-line R parser trace, whitespace-
    # collapsed -- see .report_file_findings_by_file()'s own comment),
    # fundamentally unlike a short list of file/path names, and a file that
    # fails to parse at all typically has no OTHER findings to fold it
    # with anyway (code_check never ran its other checks against
    # unparseable content).
    missing_tbl <- Filter(\(tbl) identical(names(tbl), c("File name", "Missing Files")), tbls)
    abs_tbl <- Filter(\(tbl) identical(names(tbl), c("File name", "Absolute paths found")), tbls)
    missing_by_file <- if (length(missing_tbl) > 0)
      .report_file_findings_by_file(missing_tbl[[1]], "File name", "Missing Files") else list()
    abs_by_file <- if (length(abs_tbl) > 0)
      .report_file_findings_by_file(abs_tbl[[1]], "File name", "Absolute paths found") else list()

    folded_bullets <- character(0)
    # Two DIFFERENT physical files (e.g. an OSF "Archive of OSF Storage" zip
    # copy sitting alongside the real folder) can share the same bare file
    # name, which is all code_check's own report table carries -- unioning
    # their finding lists under one name is the same collapse-identical-
    # duplicates call already made for the single-table case (per the
    # user's own call on this tradeoff), now applied across both tables at
    # once via the union below.
    all_files <- union(names(missing_by_file), names(abs_by_file))
    if (length(all_files) > 0) {
      # The flagged values themselves (the file/path names actually found,
      # e.g. "file.csv", "/lisa/file.csv") are bolded -- the host file name
      # before the colon is not, per the user's own distinction between
      # "the file the issue was found IN" and "the result of the check".
      # <strong>, not **bold**: a found value can contain a run of
      # underscores immediately against the bold delimiter, which
      # CommonMark's emphasis-matching does not always resolve as bold (see
      # the repo_check renderer's own comment for a confirmed live case) --
      # raw HTML has no such ambiguity.
      # "In <file>: we observed a missing file: ...; and an absolute path
      # ..." -- plain-English sentence instead of the terser "<file>:
      # missing file ...; absolute path ..." label-style line, per the
      # user's own rewording request. Each clause gets its own article ("a
      # missing file", "an absolute path") rather than a shared one, since
      # "a missing file and absolute path" would misleadingly read as if
      # "absolute path" also took the "a" from "a missing file". Joined with
      # "; and " between every clause (not just before the last one) to
      # read as one flowing sentence regardless of how many clause types a
      # file has -- currently always 1 or 2 (missing file, absolute path),
      # but written to still read naturally if a third ever joins them.
      folded_bullets <- vapply(all_files, \(f) {
        parts <- c(
          if (!is.null(missing_by_file[[f]])) sprintf("a missing file: <strong>%s</strong>", paste(missing_by_file[[f]], collapse = ", ")),
          if (!is.null(abs_by_file[[f]])) sprintf("an absolute path <strong>%s</strong>", paste(abs_by_file[[f]], collapse = ", "))
        )
        sprintf("- In %s: we observed %s", f, paste(parts, collapse = "; and "))
      }, character(1), USE.NAMES = FALSE)
    }

    parse_bullets <- lapply(tbls, \(tbl) {
      if (identical(names(tbl), c("File name", "Error Message"))) {
        return(.report_file_finding_bullets(tbl, "File name", "Error Message",
                                            "parse error", split = FALSE))
      }
      NULL
    })
    parse_bullets <- unlist(Filter(Negate(is.null), parse_bullets))

    bullets <- unique(c(folded_bullets, parse_bullets))

    other_tbls <- Filter(\(tbl) {
      cols <- names(tbl)
      !identical(cols, c("File name", "Missing Files")) &&
        !identical(cols, c("File name", "Absolute paths found")) &&
        !identical(cols, c("File name", "Error Message")) &&
        !identical(cols, c("File Name", "% Comments", "Missing Files",
                          "Absolute Paths", "Code Between Libraries"))
    }, tbls)
    generic <- lapply(.report_merge_tables(other_tbls), .report_group_table) |>
      unlist()

    c(bullets, generic) %||% character(0)
  },
  # codebook_check.R's report has a per-file "Column Documentation" tabset
  # (one table per data file, columns Column | Documented | Label |
  # Codebook Variable | Source | Status -- codebook_file_tabset() drops
  # source_file per tab) and, when any exist, a "Documented but Unused
  # Variables" table (Variable | Label | Source). The generic renderer has
  # no notion of "this column is a status worth counting" vs "this column
  # is a fact about the row" for either shape -- it grouped Column itself
  # (every undocumented column repeats as its own one-row group) and, worse,
  # relabelled a bare Variable/Label value as a quoted "sentence" (per the
  # user's own report: "id_number" and "dependent variable" are not
  # sentences). Both tables already answer the user's two actual questions
  # directly -- which data columns have no codebook entry, and which
  # codebook entries are never used -- so this renders those two plain
  # lists instead of running either table through the generic grouping.
  codebook_check = function(module_output) {
    tbls <- .report_extract_tables(module_output$report)

    doc_tbls <- Filter(\(tbl) identical(names(tbl),
      c("Column", "Documented", "Label", "Codebook Variable", "Source", "Status")), tbls)
    undoc_bullets <- if (length(doc_tbls) > 0) {
      doc_tbl <- dplyr::bind_rows(doc_tbls)
      undoc <- unique(doc_tbl$Column[doc_tbl$Documented == "no"])
      if (length(undoc) > 0)
        # Each column name bolded individually (not the whole joined list as
        # one span), per the user's own request to bold the result of the
        # check -- here, the specific column names found. <strong>, not
        # **bold**: a real column name commonly contains underscores (e.g.
        # "subject_id"), which next to "**" is not always resolved as bold
        # by CommonMark's emphasis-matching (confirmed live elsewhere in
        # this file -- see the repo_check renderer's own comment).
        sprintf("- The following data column%s %s not documented in a codebook: %s",
               if (length(undoc) == 1) "" else "s",
               if (length(undoc) == 1) "is" else "are",
               paste(sprintf("<strong>%s</strong>", undoc), collapse = ", "))
      else character(0)
    } else {
      character(0)
    }

    unused_tbl <- Filter(\(tbl) identical(names(tbl), c("Variable", "Label", "Source")), tbls)
    unused_bullets <- if (length(unused_tbl) > 0 && nrow(unused_tbl[[1]]) > 0) {
      vars <- unused_tbl[[1]]$Variable
      sprintf("- The following codebook variable%s %s not appear in the data: %s",
             if (length(vars) == 1) "" else "s",
             if (length(vars) == 1) "does" else "do",
             paste(sprintf("<strong>%s</strong>", vars), collapse = ", "))
    } else {
      character(0)
    }

    c(undoc_bullets, unused_bullets)
  },
  # data_check.R's report always includes a raw-data preview (one table per
  # file, columns named after the data's own column names, e.g. "id" |
  # "dv" | "binary") and a descriptives overview (Column | Representation |
  # Level | ... | Max) -- both unconditional context about the data
  # itself, shown whether or not anything is wrong with it. The ONLY table
  # that means "here is a problem" is "Issues Identified" (File | Column |
  # Issues, built from all_issue_findings), which only exists in the report
  # text at all when something was actually flagged. Generic
  # merging/grouping has no way to tell a data preview apart from an
  # issues table -- both are "a table with repeated-looking column names"
  # -- so this looks for that one specific column signature instead, and
  # returns nothing (not even a one-row-per-preview dump) when no table
  # matches it, since "no issues" means exactly that.
  data_check = function(module_output) {
    tbls <- .report_extract_tables(module_output$report)
    issues_tbl <- Filter(\(tbl) identical(names(tbl), c("File", "Column", "Issues")),
                         tbls)
    if (length(issues_tbl) == 0) return(character(0))

    issues_tbl <- issues_tbl[[1]]
    # Issues cells are HTML built by data_check's own .dv_issue_cell() --
    # `<span title='...'>icon label</span>`, one such span per line when a
    # column has more than one distinct issue, newline-joined -- except
    # scroll_table() itself (not data_check) turns every "\n" in a
    # character column into a literal "<br>" before the table is deparsed
    # into the report text, so by the time this runs the separator between
    # two issues on the same column is "<br>", not "\n". Stripped back to
    # plain text (tag and tooltip removed) since a brief to-do line is
    # plain markdown, not raw HTML, then flattened to one (issue, column,
    # file) row per issue -- a column with two distinct issues becomes two
    # rows here, one per issue, so each groups with its own kind below
    # rather than staying bundled with an unrelated second issue on the
    # same column.
    plain_issues <- gsub("<span[^>]*>\\s*|\\s*</span>", "",
                         issues_tbl$Issues) |>
      strsplit("<br>")
    n_issues <- lengths(plain_issues)
    flat <- data.frame(
      issue  = unlist(plain_issues),
      column = rep(issues_tbl$Column, n_issues),
      file   = rep(issues_tbl$File, n_issues)
    )

    groups <- split(seq_len(nrow(flat)), flat$issue)
    vapply(groups, \(rows) {
      g_n <- length(rows)
      where <- sprintf('"%s" in "%s"', flat$column[rows], flat$file[rows])
      sprintf("- %d item%s: %s, namely %s", g_n, if (g_n == 1) "" else "s",
             flat$issue[rows[1]], paste(where, collapse = "; "))
    }, character(1), USE.NAMES = FALSE)
  },
  # repo_check.R's report is mostly unconditional inventory, same pattern as
  # data_check's raw previews: a per-repository stats table (Repository |
  # Platform | Error | All Files | ...), a full file manifest (Repository |
  # File | Size | Type), and up to one "File | Group | Path" table PER DATA
  # TYPE from its "see how every file was classified" audit section -- all
  # shown whether or not anything is wrong. The ONE table that is actual
  # findings is "File | Rule | Severity | Detail" (naming_tbl, built from
  # check_file_naming() -- confirmed every row it emits is a real rule
  # violation, never a clean/passing file, so no further filtering is
  # needed before grouping by Rule). The per-repository stats table's Error
  # column, when present and non-NA for a row (repo_check drops the column
  # entirely when every repository resolved cleanly), is also surfaced --
  # the one piece of that otherwise-inventory table that is itself a
  # problem (a private/inaccessible/failed repository).
  repo_check = function(module_output) {
    tbls <- .report_extract_tables(module_output$report)

    naming_tbl <- Filter(\(tbl) identical(names(tbl), c("File", "Rule", "Severity", "Detail")),
                         tbls)
    # Grouped by FILE, not by Rule: grouping by rule split what the problem is
    # and which file it is in across separate lines/groups (a file violating
    # two rules showed up once per rule, each time in a different group, with
    # no single line saying "here is everything wrong with this one file") --
    # per the user's own report, the same "problem and location spread across
    # rows" mistake already fixed for code_check's missing-file/absolute-path
    # bullets. One bullet per file instead, folding every rule that file
    # violates (with its own per-rule detail, e.g. "contains a space") into
    # that one line, found values bolded per the user's own request.
    naming_bullets <- if (length(naming_tbl) > 0 && nrow(naming_tbl[[1]]) > 0) {
      naming_tbl <- naming_tbl[[1]]
      groups <- split(seq_len(nrow(naming_tbl)), naming_tbl$File)
      vapply(groups, \(rows) {
        findings <- sprintf("%s (%s)", naming_tbl$Rule[rows], naming_tbl$Detail[rows])
        # <strong>, not **bold**: a file name here can contain a run of
        # underscores (e.g. "...___CODEBOOK.csv") immediately next to the
        # closing "**", which CommonMark's emphasis-delimiter matching does
        # not always resolve as bold -- confirmed live, rendered as literal
        # asterisks instead of <strong> for exactly such a name. Raw HTML has
        # no such ambiguity.
        sprintf('- <strong>%s</strong>: %s', naming_tbl$File[rows[1]], paste(findings, collapse = "; "))
      }, character(1), USE.NAMES = FALSE)
    } else {
      character(0)
    }

    repo_tbl <- Filter(\(tbl) "Error" %in% names(tbl) && "Repository" %in% names(tbl) &&
                         !"File" %in% names(tbl),
                       tbls)
    error_bullets <- if (length(repo_tbl) > 0) {
      repo_tbl <- repo_tbl[[1]]
      has_error <- !is.na(repo_tbl$Error) & nzchar(repo_tbl$Error)
      if (any(has_error)) {
        sprintf('- %s: "%s"', repo_tbl$Error[has_error], repo_tbl$Repository[has_error])
      } else {
        character(0)
      }
    } else {
      character(0)
    }

    c(error_bullets, naming_bullets)
  },
  # reproducibility_check.R's report has FOUR tables, two of which are
  # cleanly issues-only (missing_table: "File | Status | Reason", only ever
  # built when n_missing_inputs > 0; order_table: "Order | File | Runs
  # after | Basis", pure inventory of the run plan, always shown, never an
  # issue) -- same split as other modules. The other two are a shape
  # neither "pure inventory" nor "pure issues" fits: ONE ROW PER ITEM
  # regardless of outcome (exec_table has a row for every script, deliberately
  # including every "ran_ok" one, per the module's own comment: "for EVERY
  # script (not just failures)"; match_table has a row for every reported
  # statistic the module tried to reproduce, matched or not). For these
  # two, only the rows whose own status column marks them as NOT fine are
  # kept before grouping -- exec_table's Outcome != "ran_ok", match_table's
  # Confidence != "full" (confirmed against match-reported.R: confidence is
  # exactly "full"/"partial"/"none", "full" being every component matched).
  reproducibility_check = function(module_output) {
    tbls <- .report_extract_tables(module_output$report)

    # Rendered directly, not via the generic .report_group_table(): its
    # `Reason` column is already a complete, self-contained sentence per
    # file (see repro_missing_inputs()'s own `detail` values, e.g.
    # "referenced file is not present in the repository, but a
    # similarly-named file exists: ..."), not a short status code worth
    # counting -- the generic grouping treated it as quoted evidence for a
    # separate "Status: absent" count, producing a count that duplicates
    # the module's own summary_text ("2 referenced inputs unavailable")
    # immediately followed by the same two files relabelled as "sentences"
    # (per the user's own report: neither Status nor Reason is a sentence).
    # One plain bullet per file instead says what the summary already
    # counted, without restating the count or misnaming the text.
    missing_tbl <- Filter(\(tbl) identical(names(tbl), c("File", "Status", "Reason")), tbls)
    missing_bullets <- if (length(missing_tbl) > 0 && nrow(missing_tbl[[1]]) > 0) {
      mt <- missing_tbl[[1]]
      sprintf("- %s: %s", mt$File, mt$Reason)
    } else {
      character(0)
    }

    exec_tbl <- Filter(\(tbl) identical(names(tbl), c("File", "Outcome", "Detail", "Time (s)")),
                       tbls)
    exec_bullets <- if (length(exec_tbl) > 0) {
      exec_tbl <- exec_tbl[[1]]
      # a model file or other non-R content is not a script, so not a failure
      flagged <- exec_tbl[!exec_tbl$Outcome %in% c("ran_ok", "jags_model", "not_r_content",
                                                   "defines_functions", "not_analysis", "empty"),
                          c("File", "Outcome", "Detail")]

      # errored/timed_out are the two outcomes with a real, distinct
      # stdout/stderr transcript per file worth reading (per the user's
      # own request) -- each gets its own line plus that transcript, as
      # plain indented text (not a nested bullet list -- see
      # .report_find_callout()'s own comment on why a Quarto callout div
      # cannot safely nest inside the brief to-do list this feeds into).
      # The remaining outcomes (skipped_missing_inputs, not_parsed,
      # dependency_unavailable) never ran at all, so there is no
      # meaningfully different transcript per file -- those stay grouped
      # exactly as the generic renderer already does for every other
      # module.
      has_transcript <- flagged$Outcome %in% c("errored", "timed_out")
      transcript_rows <- flagged[has_transcript, ]
      grouped_rows <- flagged[!has_transcript, ]

      # One bullet per outcome naming the actual files, instead of the
      # generic renderer's "N items: Outcome: skipped_missing_inputs ...
      # These issues were observed in the following sentences: > bad.R"
      # (per the user's own report: a bare file name is not a sentence,
      # and the outcome code is not evidence to quote -- it is the status
      # itself). Grouped by Outcome so e.g. every skipped_missing_inputs
      # file is named together on one line.
      grouped_bullets <- if (nrow(grouped_rows) > 0) {
        outcome_labels <- c(
          skipped_missing_inputs = "could not be run because a referenced input file is missing",
          not_parsed              = "could not be parsed and so could not be run",
          python2                 = "are written for Python 2 and so could not be run",
          docker_failed           = "could not be run because Docker failed, which says nothing about the code",
          not_downloaded          = "could not be tried, because they need a file the deposit holds but that we did not download",
          not_read                = "could not be read by metacheck, which may be a problem of the computer that ran the check (the reason is in the table)",
          needs_a_person          = "need a person to choose a file, answer a question, use an app or give a program its arguments",
          needs_internet          = "need the internet, which is off during the run, or could not reach what they asked for",
          download_too_large      = "were stopped for downloading more than our limits allow",
          out_of_memory           = "ran out of the memory each script can use here, which says nothing about the code",
          dependency_unavailable  = "could not be run because a required dependency is unavailable",
          skipped_time_limit      = "could not be started because the time for all scripts together had run out"
        )
        groups <- split(seq_len(nrow(grouped_rows)), grouped_rows$Outcome)
        vapply(groups, \(rows) {
          outcome <- grouped_rows$Outcome[rows[1]]
          label <- outcome_labels[[outcome]] %||% outcome
          files <- paste(grouped_rows$File[rows], collapse = ", ")
          sprintf("- The following file%s %s: %s",
                 if (length(rows) == 1) "" else "s", label, files)
        }, character(1), USE.NAMES = FALSE)
      } else {
        character(0)
      }

      # errored/timed_out read as "The following file(s) resulted in an
      # error/timed out when run", not the outcome code prefixed onto the
      # file name (the old "- errored: "good-example.R"" reads backwards --
      # per the user's own report).
      transcript_bullets <- vapply(seq_len(nrow(transcript_rows)), \(i) {
        file <- transcript_rows$File[i]
        outcome <- transcript_rows$Outcome[i]
        outcome_text <- if (outcome == "timed_out") "timed out when run" else
          "resulted in an error when run"
        # the title is written with .repro_safe_title() (.repro_output_blocks()),
        # which drops " { } and backticks from the file name: look it up the same way
        callout <- .report_find_callout(module_output$report,
                                        sprintf("Output \u2014 %s (%s)", .repro_safe_title(file), outcome))
        bullet <- sprintf("- The following file %s (see Error details below for more information): %s",
                          outcome_text, file)
        if (is.null(callout)) return(bullet)

        details <- sprintf(
          "    <details><summary>Error details</summary>\n\n    %s\n\n    </details>",
          gsub("\n", "\n    ", callout$body)
        )
        paste(bullet, details, sep = "\n")
      }, character(1))

      c(grouped_bullets, transcript_bullets)
    } else {
      character(0)
    }

    match_tbl <- Filter(\(tbl) all(c("Reported", "Found", "Confidence") %in% names(tbl)), tbls)
    match_bullets <- if (length(match_tbl) > 0) {
      match_tbl <- match_tbl[[1]]
      match_tbl <- match_tbl[match_tbl$Confidence != "full", ]
      if (nrow(match_tbl) > 0) {
        # Not left to .report_group_table()'s own cardinality guess: with
        # as few rows as this table usually has, Plausible (mostly a blank
        # string) can look lower-cardinality than Confidence by sheer
        # coincidence and get grouped on instead -- Confidence (this
        # table's actual severity signal, per match-reported.R) is named
        # explicitly here rather than guessed at.
        groups <- split(seq_len(nrow(match_tbl)), match_tbl$Confidence)
        vapply(groups, \(rows) {
          g_n <- length(rows)
          where <- sprintf('"%s" (found: %s)', match_tbl$Reported[rows],
                           ifelse(nzchar(match_tbl$Found[rows]),
                                  match_tbl$Found[rows], "no"))
          sprintf("- %d item%s: confidence %s, namely %s", g_n,
                 if (g_n == 1) "" else "s", match_tbl$Confidence[rows[1]],
                 paste(where, collapse = "; "))
        }, character(1), USE.NAMES = FALSE)
      } else {
        character(0)
      }
    } else {
      character(0)
    }

    c(missing_bullets, exec_bullets, match_bullets)
  },
  # stat_effect_size.R's report has two tables that genuinely overlap: a
  # bare one-column vector of sentences missing an effect size entirely
  # (scroll_table(table_missing$text) -- unnamed, since it is a plain
  # character vector, not a data frame), and "detail_table" (explicitly
  # titled "All detected and assessed stats" in the module's own text --
  # EVERY detected test, matched and unmatched alike, inventory like
  # data_check's/repo_check's full-audit tables), which repeats those same
  # missing-effect-size sentences as rows with Effect Size == NA alongside
  # every clean one. Brief mode reports the missing sentences once (from
  # the first table, since it is already issues-only) and, from
  # detail_table, only rows coherence-checked as "no_match" -- a confirmed
  # inconsistency between the effect size and its test statistic.
  # "indeterminate" (the checker genuinely could not tell, e.g. a
  # non-integer df) is deliberately excluded per the user's own call: it
  # is not a confirmed problem, and showing it as a to-do item would read
  # as a false accusation.
  stat_effect_size = function(module_output) {
    tbls <- .report_extract_tables(module_output$report)

    missing_tbl <- Filter(\(tbl) identical(names(tbl), ""), tbls)
    missing_bullets <- if (length(missing_tbl) > 0) {
      sprintf('- missing effect size, namely "%s"', missing_tbl[[1]][[1]])
    } else {
      character(0)
    }

    detail_tbl <- Filter(\(tbl) all(c("d Coherence", "eta Coherence") %in% names(tbl)), tbls)
    coherence_bullets <- if (length(detail_tbl) > 0) {
      detail_tbl <- detail_tbl[[1]]
      no_match <- detail_tbl$`d Coherence` == "no_match" |
        detail_tbl$`eta Coherence` == "no_match"
      no_match[is.na(no_match)] <- FALSE
      if (any(no_match)) .report_group_table(detail_tbl[no_match, ]) else character(0)
    } else {
      character(0)
    }

    c(missing_bullets, coherence_bullets)
  },
  # prereg_check.R's report names an AsPredicted link that could not be read
  # in a sentence, not in a table. The trials the article only mentions have a
  # table, but are nothing to do for its authors.
  prereg_check = function(module_output) {
    ap <- unique(module_output$aspredicted_not_read[c("link", "error")])
    ap_bullets <- if (NROW(ap) > 0) {
      by_reason <- split(link(ap$link), ap$error)
      sprintf("- Could not be read (%s): %s", names(by_reason),
              vapply(by_reason, paste, character(1), collapse = ", "))
    }

    mentioned <- grepl("Other registered studies named in the article",
                       module_output$report, fixed = TRUE)
    tbls <- .report_extract_tables(module_output$report[!mentioned])
    c(ap_bullets, unlist(lapply(.report_merge_tables(tbls), .report_group_table)))
  }
)

.report_flagged_bullets <- function(module_output) {
  report <- module_output$report
  if (is.null(report) || all(report == "")) return(character(0))

  module_renderer <- .report_module_bullets[[module_output$module %||% ""]]
  if (!is.null(module_renderer)) {
    return(module_renderer(module_output) %||% character(0))
  }

  tbls <- .report_extract_tables(report)
  if (length(tbls) == 0) return(character(0))

  # Filtered AFTER merging, not before: power.R's own two tables share rows
  # via power_id (see .report_merge_tables()), and filtering info_table's
  # power_type down to "unknown" rows before that join would leave the
  # dropped rows' power_id values unmatched on the other side, surfacing as
  # a spurious "power_type: NA" group once merge(..., all = TRUE) pads them.
  merged <- .report_merge_tables(tbls)

  table_filter <- .report_table_filters[[module_output$module %||% ""]]
  if (!is.null(table_filter)) {
    merged <- lapply(merged, table_filter)
    merged <- Filter(\(t) nrow(t) > 0, merged)
    if (length(merged) == 0) return(character(0))
  }

  bullets <- lapply(merged, .report_group_table) |>
    unlist()

  bullets %||% character(0)
}

#' Make Scroll Table
#'
#' A helper function for making module reports.
#'
#' See [quarto article layout](https://quarto.org/docs/authoring/article-layout.html) for column options. The most common are "body" (centre column), "page" (span all columns"), and "margin" (only in right margin).
#'
#' To set colwidths, use a numeric or character vector. For a numeric vector, numbers greater than 1 will be interpreted as pixels, less than 1 as percents. Character vectors will be passed as is (e.g., "3em"). If you only want to specify some columns, set the others to NA, like c(200, NA, 200, NA).
#'
#' The report shows at most the first 100 rows and the first 100 columns of a table, and cuts text cells longer than 300 characters (a cell holding a link is left whole); a line under the table says what is left out. Change these numbers with `options(metacheck.report_max_rows = , metacheck.report_max_cols = , metacheck.report_max_cell_chars = )`.
#'
#' @param table the data frame to show in a table, or a vector for a list
#' @param colwidths set column widths as a vector of px (number > 1) or percent (numbers <= 1)
#' @param maxrows if the table has more rows than this, paginate
#' @param escape whether or not to escape HTML special characters in table cells and headers
#' @param column which quarto column to show tables in
#' @param maxchars cut text cells longer than this; `Inf` shows all text, and the default `NULL` uses the option `metacheck.report_max_cell_chars` (300 characters if it is not set)
#'
#' @returns a raw HTML markdown block (` ```{=html} `) rendering this table without R execution
#' @export
#'
#' @examples
#' scroll_table(LETTERS)
scroll_table <- function(table,
                         colwidths = "auto",
                         maxrows = 2,
                         escape = FALSE,
                         column = "body",
                         maxchars = NULL) {
  # convert vectors to a table
  if (is.atomic(table)) {
    table <- data.frame(table)
    colnames(table) <- ""
  }

  # return nothing if no table contents
  if (is.null(table) || nrow(table) == 0 || ncol(table) == 0) {
    return("")
  }

  # the rows, columns and characters the report shows (.report_table_limits());
  # cut before line breaks become <br>, so no <br> is cut in two
  n_cols <- ncol(table)
  limited <- .report_table_limits(table, max_chars = maxchars)
  table <- limited$table
  # widths for columns left out are dropped with them
  if (ncol(table) < n_cols && length(colwidths) > ncol(table)) {
    colwidths <- colwidths[seq_len(ncol(table))]
  }

  # replace line breaks with <br>
  # by position: a blank or repeated column name is not found by name, so
  # those columns kept their line breaks (U131)
  for (j in seq_along(table)) {
    if (is.factor(table[[j]])) table[[j]] <- as.character(table[[j]])
    if (is.character(table[[j]])) {
      table[[j]] <- gsub("\n", "<br>", table[[j]])
    }
  }

  html <- .report_table_html(
    table,
    colwidths = colwidths,
    maxrows = maxrows,
    escape = escape,
    column = column
  )

  md <- paste0("\n```{=html}\n", html, "\n```\n")
  if (!is.null(limited$note)) md <- paste0(md, "\n", limited$note, "\n")

  return(md)
}

# ---- Standalone HTML tables for reports without R chunks (D75) --------------

.report_html_escape_text <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("`", "&#96;", x, fixed = TRUE)
}

.report_html_escape_attr <- function(x) {
  x <- .report_html_escape_text(x)
  gsub('"', "&quot;", x, fixed = TRUE)
}

# Allow only safe inline formatting HTML tags inside escape = FALSE table cells
# and headers; escape any other `<` (including `<script>`, `</table>`, `<tr`,
# `<haven_labelled>`, and bare math like `p<alpha` or `x<y`) plus all backticks
# (`&#96;`). Keeps links/spans/<br>/<wbr> intact while preventing XSS, table
# breakout, libxml2 cell-count loss, and knitr R-chunk/inline-R injection.
.report_safe_inline_re <- paste0(
  "(?i)<(?!(?:/?(?:a|abbr|b|br|code|del|em|i|ins|kbd|mark|s|small|span|",
  "strong|sub|sup|u|wbr)(?:\\s[^<>]*|\\s*/?)>))"
)

# Makes inert all that knitr would run in a report's text (#854). A report
# quotes text from the paper and its files (script output, code lines, file
# and column names, the paper's title), and knitr runs inline code
# (`` `r ...` ``, and Quarto's `` `{r} ...` ``) and code chunks (a line
# ```` ```{r} ````, or of another engine such as bash) wherever they stand,
# inside fenced blocks and the YAML header too. metacheck's own report text
# holds neither, so a zero-width space is put after the opening backtick of
# each: knitr no longer finds them, and the reader sees the same characters.
# A ```{=html} block (a table) is left as it is.
#
# With `quarto = TRUE`, for a page Quarto builds, Quarto's shortcodes are made
# inert as well. Quarto replaces `{{< env NAME >}}` by the value of an
# environment variable and `{{< include file >}}` by a file's content,
# wherever they stand: in the YAML header, in inline code and fenced blocks
# too, also when spread over lines. A file name or a README line of a
# stranger's upload could so put a key or a file of the computer that builds
# the report into the report. Each is written in Quarto's own escaped form,
# with a third brace on both sides, which Quarto shows as the text itself; a
# zero-width space, as for knitr, stops the build when it stands in the YAML
# header. The two shortcodes of metacheck's own template (the version and
# the date, _report.qmd) stay as they are.
.report_inert_code <- function(x, quarto = FALSE) {
  zw <- "\u200b"
  # a chunk header: ```{r}, ``` {bash}, > ```{python}, ...
  x <- gsub("(?m)^([\t >]*`{3,})(?=\\s*\\{[a-zA-Z0-9_])", paste0("\\1", zw), x, perl = TRUE)
  # inline code: `r ...`, `r#...` and `{r} ...`
  x <- gsub("`(?=r[ #]|\\{[a-zA-Z0-9_])", paste0("`", zw), x, perl = TRUE)
  if (isTRUE(quarto)) x <- .report_inert_shortcodes(x)
  x
}

.report_inert_shortcodes <- function(x) {
  has <- grepl("{{<", x, fixed = TRUE)
  if (!any(has)) return(x)
  own <- "meta metacheck\\.(?:version|report-created)"
  # the closing braces first: the pattern for them looks back at the opening
  x[has] <- gsub(paste0("(?<!\\{\\{< meta metacheck\\.version )",
                        "(?<!\\{\\{< meta metacheck\\.report-created )>\\}\\}"),
                 ">}}}", x[has], perl = TRUE)
  x[has] <- gsub(paste0("\\{\\{<(?! ", own, " >\\}\\})"), "{{{<", x[has], perl = TRUE)
  x
}

.report_sanitize_table_html <- function(x) {
  x <- gsub(.report_safe_inline_re, "&lt;", x, perl = TRUE)
  gsub("`", "&#96;", x, fixed = TRUE)
}

.report_table_colgroup <- function(n_cols, colwidths = "auto") {
  if (length(colwidths) == 1L && identical(colwidths, "auto")) return("")
  cols <- vapply(seq_len(n_cols), function(i) {
    x <- if (i <= length(colwidths)) colwidths[[i]] else NA
    if (is.na(x)) return("<col/>")
    if (is.numeric(x)) {
      w <- if (x > 1) paste0(x, "px") else paste0(x * 100, "%")
    } else {
      w <- .report_html_escape_attr(as.character(x))
    }
    sprintf('<col style="width:%s"/>', w)
  }, character(1L))
  paste0("<colgroup>", paste(cols, collapse = ""), "</colgroup>")
}

.report_table_length_menu <- function(page_length) {
  pl <- as.numeric(page_length)
  lengths <- sort(unique(c(pl, 10, 25, 50)))
  vals <- c(lengths, -1)
  labels <- c(
    vapply(lengths, function(n) {
      if (isTRUE(all.equal(n, round(n)))) as.character(as.integer(round(n))) else as.character(n)
    }, character(1L)),
    "All"
  )
  opts <- vapply(seq_along(vals), function(i) {
    sel <- if (vals[[i]] == pl) " selected" else ""
    sprintf('<option value="%s"%s>%s</option>', vals[[i]], sel, .report_html_escape_text(labels[[i]]))
  }, character(1L))
  paste0(
    '<label class="dt-length">Show <select aria-label="rows per page">',
    paste(opts, collapse = ""),
    "</select> rows</label>"
  )
}

.report_table_html <- function(table, colwidths = "auto", maxrows = 2,
                               escape = FALSE, column = "body") {
  nr <- nrow(table)
  nc <- ncol(table)
  esc <- isTRUE(escape)

  col_names <- names(table)
  if (is.null(col_names)) col_names <- rep("", nc)
  # Strip any line breaks in column names so untrusted headers can never break
  # out of the ```{=html} raw block and inject executable ```{r} chunks (D75).
  col_names <- gsub("\r\n|\r|\n", " ", col_names, perl = TRUE)
  numeric_cols <- vapply(seq_len(nc), function(j) {
    v <- table[[j]]
    is.numeric(v) && !is.logical(v) && !inherits(v, c("Date", "POSIXt"))
  }, logical(1L))

  hdr_labels <- if (esc) {
    .report_html_escape_text(col_names)
  } else {
    .report_sanitize_table_html(gsub("_", "_<wbr>", col_names, fixed = TRUE))
  }
  hdr_cells <- vapply(seq_len(nc), function(j) {
    cls <- if (numeric_cols[[j]]) ' class="dt-right"' else ""
    paste0("<th", cls, ">", hdr_labels[[j]], "</th>")
  }, character(1L))
  header_html <- paste(hdr_cells, collapse = "")
  colgroup <- .report_table_colgroup(nc, colwidths)

  cell_cols <- lapply(seq_len(nc), function(j) {
    v <- table[[j]]
    na_mask <- if (is.list(v)) vapply(v, is.null, logical(1L)) else is.na(v)
    txt <- if (is.list(v)) {
      vapply(v, function(el) {
        if (is.null(el) || !length(el)) "" else paste(as.character(el), collapse = ", ")
      }, character(1L))
    } else {
      as.character(v)
    }
    txt[na_mask] <- ""
    if (esc) {
      txt <- .report_html_escape_text(txt)
      txt <- gsub("\r\n|\r|\n", "<br>", txt, perl = TRUE)
    } else {
      txt <- gsub("\r\n|\r|\n", "<br>", txt, perl = TRUE)
      txt <- .report_sanitize_table_html(txt)
    }
    cls <- if (numeric_cols[[j]]) ' class="dt-right"' else ""
    na_attr <- ifelse(na_mask, ' data-na="1"', "")
    paste0("<td", cls, na_attr, ">", txt, "</td>")
  })
  row_inners <- if (nr > 0L) do.call(paste0, cell_cols) else character(0)
  esc_attr <- if (esc) ' data-escape="1"' else ""

  parity <- rep_len(c("odd", "even"), nr)
  rows_html <- if (nr > 0L) {
    paste0('<tr class="', parity, '">', row_inners, "</tr>", collapse = "")
  } else ""

  paged <- nr > maxrows
  wrap_cls <- if (!identical(column, "body")) {
    paste0("datatables column-", .report_html_escape_attr(column))
  } else {
    "datatables"
  }
  attrs <- if (paged) sprintf(' data-page-length="%d"', as.integer(maxrows)) else ""
  pager <- if (paged) {
    paste0(
      '<div class="dt-top">',
      .report_table_length_menu(maxrows),
      '<nav class="dt-paging" aria-label="pages"></nav></div>'
    )
  } else ""

  html <- paste0(
    '<div class="', wrap_cls, '"', attrs, ">",
    pager,
    '<div class="dt-scroll"><table class="dataTable display"', esc_attr, ">",
    colgroup, "<thead><tr>", header_html, "</tr></thead>",
    "<tbody>", rows_html, "</tbody></table></div></div>"
  )
  # Final invariant: zero raw newlines may survive inside the ```{=html} block.
  gsub("[\r\n]+", " ", html, perl = TRUE)
}

# Convert interactive `<div class="datatables">` HTML blocks (from
# scroll_table()) into static CSS-only `<div class="dt-static-wrap">` tables
# at render time for simple/simple_brief/checklist reports (D75 + D132).
.report_datatables_to_static_one <- function(html) {
  open_m <- regexec('<div class="datatables([^"]*)"(?: data-page-length="([0-9]+)")?>', html, perl = TRUE)
  caps <- regmatches(html, open_m)[[1L]]
  if (!length(caps)) return(html)
  extra_cls <- caps[[2L]]
  page_len <- if (length(caps) >= 3L && nzchar(caps[[3L]])) as.integer(caps[[3L]]) else NA_integer_

  tbl_m <- regexpr("(?s)<table class=\"dataTable display\".*?</table>", html, perl = TRUE)
  if (tbl_m[[1L]] < 0L) return(html)
  tbl <- regmatches(html, tbl_m)
  tbl <- sub('<table class="dataTable display"', '<table class="dt-static"', tbl, fixed = TRUE)
  tbl <- gsub('<tr class="(?:odd|even)">', "<tr>", tbl, perl = TRUE)

  if (!is.na(page_len)) {
    height <- sprintf("%.0fem", (page_len + 1) * 2.5)
    tbl <- sprintf('<div class="dt-static-scroll" style="max-height:%s;overflow:auto;">%s</div>',
                   height, tbl)
  }
  paste0('<div class="dt-static-wrap', extra_cls, '">', tbl, "</div>")
}

.report_html_tables_static <- function(text) {
  if (!is.character(text) || !length(text)) return(text)
  pat <- "(?s)```\\{=html\\}\\n(<div class=\"datatables.*?)\\n```"
  vapply(text, function(x) {
    if (is.na(x) || !grepl('class="datatables', x, fixed = TRUE)) return(x)
    m <- gregexpr(pat, x, perl = TRUE)
    hits <- regmatches(x, m)[[1L]]
    if (!length(hits)) return(x)
    repls <- vapply(hits, function(h) {
      inner <- sub(pat, "\\1", h, perl = TRUE)
      paste0("```{=html}\n", .report_datatables_to_static_one(inner), "\n```")
    }, character(1L))
    regmatches(x, m) <- list(repls)
    x
  }, character(1L), USE.NAMES = FALSE)
}

# Lightweight CSS + client-side pagination script appended once to interactive
# reports that contain standalone HTML tables (D75). Zero R / DT / jQuery deps.
.report_datatables_assets <- function() {
  paste0(
    "```{=html}\n",
    "<style>\n",
    ".datatables { margin: 0.5em 0; max-width: 100%; }\n",
    ".datatables .dt-scroll { overflow-x: auto; }\n",
    "table.dataTable { width: 100%; border-collapse: collapse; border: 1px solid #d8dee2; }\n",
    "table.dataTable th, table.dataTable td { padding: 0.35em 0.6em; border: 1px solid #d8dee2; vertical-align: top; text-align: left; }\n",
    "table.dataTable .dt-right { text-align: right; }\n",
    "table.dataTable tr.odd { background-color: #ffffff; }\n",
    "table.dataTable tr.even { background-color: #f6f7f7; }\n",
    ".quarto-dark table.dataTable, .quarto-dark table.dataTable th, .quarto-dark table.dataTable td { border-color: #555; }\n",
    ".quarto-dark table.dataTable tr.odd { background-color: #222; }\n",
    ".quarto-dark table.dataTable tr.even { background-color: #333; }\n",
    ".dt-top { display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 0.5em; margin: 0.25em 0; }\n",
    ".dt-length select { margin: 0 0.3em; }\n",
    ".dt-paging button { background: transparent; color: inherit; border: 1px solid transparent; border-radius: 0.2em; padding: 0.1em 0.55em; margin: 0 0.1em; cursor: pointer; font: inherit; font-size: 0.875em; }\n",
    ".dt-paging button.current { border-color: #999; background: rgba(128,128,128,0.15); }\n",
    ".dt-paging button:disabled { opacity: 0.45; cursor: default; }\n",
    ".dt-paging .ellipsis { padding: 0 0.3em; opacity: 0.6; }\n",
    "@media print { .dt-top { display: none; } }\n",
    "</style>\n",
    "<script>\n",
    "(function () {\n",
    '  "use strict";\n',
    "  function pageButton(label, page, current, disabled) {\n",
    '    var b = document.createElement("button");\n',
    '    b.type = "button";\n',
    "    b.textContent = label;\n",
    "    b.dataset.page = String(page);\n",
    '    if (page === current && /^\\d+$/.test(label)) b.className = "current";\n',
    "    if (disabled) b.disabled = true;\n",
    "    return b;\n",
    "  }\n",
    "  function pageList(current, pages) {\n",
    "    if (pages <= 7) { var all = []; for (var i = 0; i < pages; i++) all.push(i); return all; }\n",
    "    if (current < 4) return [0, 1, 2, 3, 4, -1, pages - 1];\n",
    "    if (current > pages - 5) return [0, -1, pages - 5, pages - 4, pages - 3, pages - 2, pages - 1];\n",
    "    return [0, -1, current - 1, current, current + 1, -1, pages - 1];\n",
    "  }\n",
    "  function setupTable(wrap) {\n",
    '    var size = parseInt(wrap.getAttribute("data-page-length"), 10);\n',
    '    var rows = wrap.querySelectorAll("tbody > tr");\n',
    '    var nav = wrap.querySelector(".dt-paging");\n',
    '    var menu = wrap.querySelector(".dt-length select");\n',
    "    if (!size || size < 1 || !nav || rows.length <= size) return;\n",
    "    var pages = Math.ceil(rows.length / size);\n",
    "    function show(page) {\n",
    "      for (var i = 0; i < rows.length; i++) {\n",
    '        rows[i].style.display = (i >= page * size && i < (page + 1) * size) ? "" : "none";\n',
    "      }\n",
    '      nav.textContent = "";\n',
    '      nav.appendChild(pageButton("Previous", page - 1, page, page === 0));\n',
    "      pageList(page, pages).forEach(function (p) {\n",
    "        if (p < 0) {\n",
    '          var s = document.createElement("span");\n',
    '          s.className = "ellipsis";\n',
    '          s.textContent = "\\u2026";\n',
    "          nav.appendChild(s);\n",
    "        } else {\n",
    "          nav.appendChild(pageButton(String(p + 1), p, page, false));\n",
    "        }\n",
    "      });\n",
    '      nav.appendChild(pageButton("Next", page + 1, page, page === pages - 1));\n',
    "    }\n",
    '    nav.addEventListener("click", function (e) {\n',
    "      var t = e.target;\n",
    '      if (t && t.tagName === "BUTTON" && !t.disabled) show(parseInt(t.dataset.page, 10));\n',
    "    });\n",
    "    if (menu) {\n",
    '      menu.addEventListener("change", function () {\n',
    "        var n = parseInt(menu.value, 10);\n",
    "        size = n < 1 ? rows.length : n;\n",
    "        pages = Math.max(1, Math.ceil(rows.length / size));\n",
    "        show(0);\n",
    "      });\n",
    "    }\n",
    "    show(0);\n",
    "  }\n",
    "  function init() {\n",
    '    document.querySelectorAll(".datatables[data-page-length]").forEach(setupTable);\n',
    "  }\n",
    '  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", init);\n',
    "  else init();\n",
    "})();\n",
    "</script>\n",
    "```"
  )
}

#' Display a Table in a Report
#'
#' A function to display tables in reports.
#'
#' When [report_type()] is `"simple"`, `"simple_brief"` or `"checklist"`,
#' this renders a plain static HTML table (via `knitr::kable()`) in a CSS-only scrollable
#' box instead of a
#' `DT::datatable()` widget -- no JavaScript at all, so the report stays safe
#' to email. Every row is kept and reachable by scrolling (just like the full
#' report's paginated widget, just without the JS), except for a pathologically
#' large table, which is truncated to 500 rows (or to the option
#' `metacheck.report_max_rows`, when that is set higher) with
#' a note, so one huge table cannot make the report unboundedly large.
#'
#' @param table the data frame to show in a table, or a vector for a list
#' @param colwidths set column widths as a vector of px (number > 1) or percent (numbers <= 1)
#' @param maxrows if the table has more rows than this, paginate (full report,
#'   with a menu to show more rows per page, or all)
#'   or show a scrollbar sized to approximately this many rows (simple report)
#' @param escape whether or not to escape the table (necessary if using raw html)
#'
#' @returns the datatable (full report) or a knitr::kable object (simple report)
#' @export
#'
#' @examples
#' report_table(iris)
report_table <- function(table, colwidths = "auto", maxrows = 2, escape = FALSE) {
  # a vector is shown as a table of one column without a name, as in
  # scroll_table()
  if (is.atomic(table)) {
    table <- data.frame(table)
    colnames(table) <- ""
  }

  # replace line breaks with <br>
  # by position: a blank or repeated column name is not found by name, so
  # those columns kept their line breaks (U131)
  for (j in seq_along(table)) {
    if (is.factor(table[[j]])) table[[j]] <- as.character(table[[j]])
    if (is.character(table[[j]])) {
      table[[j]] <- gsub("\n", "<br>", table[[j]])
    }
  }

  # let col names break at _ (not in an escaped table, which would show the
  # tag as text)
  if (!isTRUE(escape)) names(table) <- gsub("_", "_<wbr>", names(table))

  if (.report_is_static(report_type())) {
    return(.report_table_static(table, colwidths, maxrows, escape))
  }

  # set up columnDef
  if (length(colwidths) == 1 && colwidths == "auto") {
    cd_code <- list()
  } else {
    # set up column width definitions
    # colwidths <- rep_len(colwidths, ncol(table))
    cd <- lapply(seq_along(colwidths), \(i) {
      x <- colwidths[[i]]
      if (is.na(x)) {
        return(NULL)
      }

      if (is.numeric(x)) {
        if (x > 1) {
          x <- paste0(x, "px")
        } else {
          x <- paste0(x * 100, "%")
        }
      }
      # targets are 0-based
      list(targets = i - 1, width = x)
    })
    cd_code <- cd[!sapply(cd, is.null)]
  }

  # set up options: a table longer than maxrows gets page buttons and a menu
  # to show more rows per page, or all of them (#408)
  dom <- ifelse(nrow(table) > maxrows, "<'top' lp>", "t")
  lengths <- sort(unique(c(maxrows, 10, 25, 50)))
  options <- list(
    dom = dom,
    autoWidth = TRUE,
    ordering = FALSE,
    pageLength = maxrows,
    lengthMenu = list(c(lengths, -1), c(as.character(lengths), "All")),
    language = list(lengthMenu = "Show _MENU_ rows"),
    columnDefs = cd_code
  )

  DT::datatable(table,
    options,
    selection = "none",
    rownames = FALSE,
    escape = escape
  )
}

# Largest number of rows a single table keeps in a simple-mode report before
# being truncated with a note -- an upfront safety cap, not the normal
# behaviour (a report-sized table is expected to stay well under this; this
# only guards against a pathologically large one making the file unboundedly
# large, since simple mode has no JS pagination to hide rows behind).
.report_table_simple_max_rows <- 500L

# Plain, static HTML table for report_type("simple"): knitr::kable() (no
# JavaScript, no htmlwidgets dependency) wrapped in a CSS-only scrollable box
# (plain `overflow` -- works in every browser and the vast majority of email
# clients, with no scripting involved) sized to roughly `maxrows` visible rows,
# so a long table is still fully reachable by scrolling rather than hidden
# behind JS-driven pagination. Column width is applied via inline <col> tags,
# since kable() itself has no per-column width option.
.report_table_static <- function(table, colwidths = "auto", maxrows = 2,
                                 escape = FALSE) {
  # Pandoc reads the cells of this raw HTML table as markdown, so a cell
  # starting like a list item ("1. General information", "- a", "* b") became
  # a list left open inside the table, and the rest of the report was nested
  # in it (confirmed: tue_datamanager_check's README sections table). The
  # marker is escaped so it shows as written.
  for (j in seq_along(table)) {   # by position, as above (U131)
    if (is.character(table[[j]])) {
      table[[j]] <- sub("^(\\s*[0-9]+)([.)]\\s)", "\\1\\\\\\2", table[[j]])
      table[[j]] <- sub("^(\\s*)([-*+]\\s)", "\\1\\\\\\2", table[[j]])
    }
  }

  # a user who sets metacheck.report_max_rows above the cap gets that many
  # rows here too, as in the full report (R-15; the cap overruled the option)
  max_rows <- max(
    .report_table_simple_max_rows,
    .report_limit_option("metacheck.report_max_rows", 100L)
  )
  n_total <- nrow(table)
  truncated <- n_total > max_rows
  if (truncated) {
    table <- utils::head(table, max_rows)
  }

  kbl <- knitr::kable(table, format = "html", escape = isTRUE(escape),
                      row.names = FALSE, table.attr = 'class="dt-static"')
  kbl <- as.character(kbl)

  # Inject a <colgroup> right after the opening <table ...> tag when explicit
  # widths were requested -- kable() has no column-width argument, and this is
  # simpler than hand-building the whole table from scratch.
  if (!(length(colwidths) == 1 && identical(colwidths, "auto"))) {
    widths <- vapply(seq_len(ncol(table)), function(i) {
      x <- if (i <= length(colwidths)) colwidths[[i]] else NA
      if (is.na(x)) return("")
      if (is.numeric(x)) x <- if (x > 1) paste0(x, "px") else paste0(x * 100, "%")
      sprintf(' style="width:%s"', x)
    }, character(1))
    # "<col .../>", not "<col ...>": Pandoc reads an unclosed <col> as an
    # element left open, then no longer pairs the simple report's
    # <div class="mc-page"> with its </div> ("Div ... unclosed ..., closing
    # implicitly"), and the page ends with a stray </div>.
    colgroup <- paste0("<colgroup>",
                       paste0("<col", widths, "/>", collapse = ""),
                       "</colgroup>")
    kbl <- sub("(<table[^>]*>)", paste0("\\1", colgroup), kbl)
  }

  # A fixed-height scroll box roughly sized to `maxrows` visible rows (~2.5em
  # each, plus the header) when the table has more rows than that -- small
  # tables render at their natural height with no scrollbar at all.
  box <- if (n_total > maxrows) {
    height <- sprintf("%.0fem", (maxrows + 1) * 2.5)
    sprintf('<div style="max-height:%s;overflow:auto;">%s</div>', height, kbl)
  } else {
    kbl
  }

  note <- if (truncated) sprintf(
    "\n\n*Showing the first %d of %d rows.*\n",
    max_rows, n_total) else ""

  # asis_output(), not a bare string: this is the last value of an R chunk
  # with no `results: 'asis'` chunk option, and knitr auto-print()s a plain
  # character vector as quoted/escaped text rather than passing it through to
  # Pandoc. asis_output() is what DT::datatable()'s own print.htmlwidget and
  # knitr::kable()'s own print method rely on under the hood for the SAME
  # purpose in the full-report path -- this makes report_table()'s simple-mode
  # branch behave identically from the chunk's point of view.
  knitr::asis_output(paste0(box, note))
}

#' Make Collapsible Section
#'
#' A helper function for making module reports.
#'
#' Always emits a canonical Quarto callout fenced div (`::: {.callout-...}`),
#' independent of [report_type()]. Static (`"simple"`, `"simple_brief"`) and
#' `"checklist"` reports rewrite callouts at render time (plain bold-headed
#' fenced divs or `<details>` boxes, respectively) so a single module run can
#' be rendered in every report format without re-running the module.
#'
#' @param text The text to put in the collapsible section; vectors will be collapse with line breaks between (e.g., into paragraphs)
#' @param title The title of the collapse header
#' @param callout the type of quarto callout block
#' @param collapse whether to collapse the block at the start
#'
#' @returns text
#' @export
#'
#' @examples
#' text <- c("Paragraph 1...", "Paragraph 2...")
#' collapse_section(text) |> cat()
collapse_section <- function(text, title = "Learn More",
                             callout = c("tip", "note", "warning", "important", "caution"),
                             collapse = TRUE) {
  callout <- match.arg(callout)
  body <- paste0(text, collapse = "\n\n")

  fmt <- '::: {.callout-%s title="%s" collapse="%s"}\n\n%s\n\n:::\n'
  sprintf(
    fmt,
    callout,
    title,
    ifelse(collapse, "true", "false"),
    body
  )
}

# The sentence that opens the report of a check on the references' DOIs
# (ref_pubpeer, ref_retraction, ref_replication, ref_miscitation): how many
# of the references could be checked, and how many could not because they
# have no DOI (#716, point 17).
.ref_checked_text <- function(n_doi, n_all) {
  n_all <- max(n_all, n_doi)
  if (n_all == n_doi) {
    return(sprintf("We checked %d reference%s with %s.", n_doi, plural(n_doi),
                   plural(n_doi, "a DOI", "DOIs")))
  }
  sprintf("We checked %d of %d references; %d had no DOI.", n_doi, n_all, n_all - n_doi)
}

# The references as the report of a reference check shows them: their text
# (`text`, one for each row of `refs`, which has their paper_id and bib_id), or,
# for a reference without text (see ref_table()), what the paper's bib table
# has of "Authors (year). Title. Container. https://doi.org/...". An empty cell
# would not say which reference the row is about.
.ref_shown <- function(text, refs, paper) {
  gap <- which(is.na(text) | !nzchar(trimws(text)))
  if (!length(gap)) return(text)
  bib <- paper_table(paper, "bib")
  # ([[: a bib table that could not be read has no columns, and $ would warn)
  row <- match(paste(refs$paper_id, refs$bib_id)[gap],
               paste(bib[["paper_id"]], bib[["bib_id"]]))
  known <- \(col) {
    x <- trimws(as.character(bib[[col]] %||% NA)[row])
    ifelse(is.na(x), "", x)
  }
  end <- \(x) sub("([^.?!])$", "\\1.", x)
  shown <- paste(
    end(trimws(paste(known("authors"), sub("(.+)", "(\\1)", known("year"))))),
    end(known("title")), end(known("container")),
    sub("(.+)", "https://doi.org/\\1", doi_clean(known("doi"))))
  shown <- trimws(gsub("\\s+", " ", shown))
  text[gap] <- ifelse(nzchar(shown), shown, text[gap])
  text
}

#' Pluralise
#'
#' Helper function for conditional plurals. For example, if you want to return "1 error" or "2 errors", you can use this in a sprintf().
#'
#' @param n the number
#' @param singular the word or ending when n = 1
#' @param plural the word or ending n != 1
#'
#' @returns a string
#' @export
#'
#' @examples
#' n <- 0:3
#' sprintf("I have %d friend%s", n, plural(n))
#' sprintf("I have %d %s", n, plural(n, "octopus", "octopi"))
plural <- function(n, singular = "", plural = "s") {
  ifelse(n == 1, singular, plural)
}


# Format a number for a cap message: whole numbers plainly (no scientific
# notation, even for large MB values like 31908), fractional numbers to one
# decimal (34.4). Never uses exponent form, which reads badly for file sizes.
.cap_num <- function(x) {
  if (is.na(x)) return("unknown")
  if (!is.finite(x)) return("Inf")
  if (isTRUE(all.equal(x, round(x))))
    format(round(x), trim = TRUE, scientific = FALSE, big.mark = "")
  else formatC(x, format = "f", digits = 1)
}


#' Build a "cannot process this many items" count-cap message
#'
#' When a unit of work (a repository, a codebook file, a survey) has more items
#' than a count cap allows, the whole unit is skipped rather than truncated.
#' Returns `NULL` when within the cap.
#'
#' Note this is a COUNT cap, and skipping is the right response because the
#' items are not independently useful — half a codebook's LLM chunks describe
#' half its variables. Download SIZE limits behave differently: they fill to
#' the budget with as many files as fit and report what was omitted (see
#' `download_repo_files()`).
#'
#' @param n_needed the number of items the unit actually has
#' @param param the name of the parameter that caps this (e.g. `"codebook_max_calls"`)
#' @param current the current value of that parameter
#' @param unit a noun for one item (e.g. `"tabular data file"`)
#' @param context a label for the unit of work skipped (e.g. the repo URL)
#' @param action the verb for what was skipped (e.g. `"extract"`, `"analyse"`)
#'
#' @returns a single string, or `NULL` when `n_needed <= current`
#' @export
#' @keywords internal
#' @examples
#' cap_gate_count(12, "codebook_max_calls", 10, unit = "codebook",
#'                context = "https://osf.io/abcde", action = "parse")
#' # within the cap: NULL
#' cap_gate_count(5, "codebook_max_calls", 10)
cap_gate_count <- function(n_needed, param, current, unit = "item",
                           context = NULL, action = "process") {
  if (is.null(n_needed) || is.na(n_needed) || n_needed <= current) return(NULL)
  where <- if (!is.null(context) && nzchar(context)) sprintf(" for %s", context) else ""
  sprintf(
    paste0("%d %s%s%s exceed%s the `%s` cap of %s. ",
           "Set `%s >= %d` to %s them; %s was skipped."),
    n_needed, unit, plural(n_needed), where,
    if (n_needed == 1) "s" else "",
    param, .cap_num(current),
    param, n_needed, action,
    if (!is.null(context) && nzchar(context)) context else "this unit")
}



#' Make an html link
#'
#' @param url the URL to link to
#' @param text the text to link
#' @param new_window whether to open in a new window
#' @param type handle common links, like "doi" ()
#'
#' @returns string
#' @export
#'
#' @examples
#' link("https://scienceverse.org")
link <- function(url, text = url, new_window = TRUE, type = "") {
  # recorded before the DOI prefix is added: sprintf() made NA into
  # "https://doi.org/NA", so a missing DOI became a link (U8)
  missing_url <- is.na(url)
  if (type == "doi") {
    url <- gsub("https?://doi.org/", "", url) |>
      sprintf("https://doi.org/%s", x = _)
  }

  nw <- ""
  text <- gsub("^https?://", "", text)
  if (new_window) nw <- " target='_blank'"
  links <- sprintf(
    "<a href='%s'%s>%s</a>",
    url, nw, text
  )
  links[missing_url | is.na(url)] <- NA

  return(links)
}


#' Format Reference
#'
#' Format a reference for display in a report.
#'
#' The argument `bib` should be a bibentry object (e.g., like those made by `citation()`, but it can also handle a bibtex object or a bibtex formatted character vector. If these do not read in as valid bibtex, the original text of bib will be returned unformatted.
#'
#' @param bib a bibentry object or list of bibentry objects
#'
#' @returns formatted text
#' @export
#'
#' @examples
#' mc <- citation("metacheck")
#' format_ref(mc)
#'
#' # handles bibtext
#' bib_mc <- utils::toBibtex(mc)
#' format_ref(bib_mc)
#'
#' # a reference made with bibentry(), and two references at once
#' ref <- bibentry(
#'   bibtype = "Article",
#'   title = paste("Improving transparency, falsifiability, and rigor by making",
#'                 "hypothesis tests machine-readable"),
#'   author = c(person("Daniel", "Lakens"), person("Lisa M.", "DeBruine")),
#'   journal = "Advances in Methods and Practices in Psychological Science",
#'   year = 2021, volume = 4, number = 2, pages = "2515245920970949",
#'   doi = "10.1177/2515245920970949"
#' )
#' format_ref(ref)
#' format_ref(c(ref, mc))
format_ref <- function(bib) {
  if (!all(sapply(bib, inherits, "bibentry"))) {
    # try parsing as bibtex
    tmpfile <- tempfile(fileext = ".bib")
    writeLines(bib, tmpfile)
    bib <- tryCatch(bibtex::read.bib(tmpfile),
      error = \(e) {
        return(bib)
      }
    )
  }

  # handle list of bibentries
  if (!inherits(bib, "bibentry") && is.list(bib)) {
    bib <- Reduce(c, bib)
  }

  formatted <- tryCatch({
      format(bib, style = "html")
    },
    error = \(e) {
      md <- format(bib, style = "md")
      return(md)
    })

  # tidy up
  gsub("\\n|<p>|</p>", " ", formatted) |> trimws()
}

# ---- Render-time markdown & brief-summary transforms (D128, D132) -----------
# Modules emit canonical, report_type()-independent Quarto markdown (callouts,
# `.panel-tabset` divs, full summary sentences). Renderers transform callouts
# and tabsets for static/checklist output and drop non-actionable summary lines
# for brief reports, so one module run can be rendered in every report format.

.report_callout_types <- c("note", "tip", "warning", "important", "caution")

.report_split_lines <- function(text) {
  if (!nzchar(text)) return("")
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  if (endsWith(text, "\n")) lines <- c(lines, "")
  lines
}

.report_fence_step <- function(line, fence) {
  m <- regexpr("^ {0,3}(`{3,}|~{3,})", line, perl = TRUE)
  if (is.null(fence)) {
    if (m[[1L]] > 0L) {
      run <- sub("^ {0,3}(`{3,}|~{3,}).*$", "\\1", line, perl = TRUE)
      return(list(is_code = TRUE, fence = run))
    }
    return(list(is_code = FALSE, fence = NULL))
  }
  if (m[[1L]] > 0L && grepl("^ {0,3}(`{3,}|~{3,})\\s*$", line, perl = TRUE)) {
    run <- sub("^ {0,3}(`{3,}|~{3,})\\s*$", "\\1", line, perl = TRUE)
    if (substr(run, 1L, 1L) == substr(fence, 1L, 1L) &&
        nchar(run) >= nchar(fence)) {
      return(list(is_code = TRUE, fence = NULL))
    }
  }
  list(is_code = TRUE, fence = fence)
}

.report_parse_attrs <- function(text) {
  attrs <- list(id = NULL, classes = character(0), kv = list())
  pat <- '#[^\\s}#.]+|\\.[^\\s}#.=]+|[A-Za-z0-9_:-]+=(?:"[^"]*"|\'[^\']*\'|[^\\s}]+)'
  m <- gregexpr(pat, text, perl = TRUE)
  toks <- regmatches(text, m)[[1L]]
  for (tok in toks) {
    ch <- substr(tok, 1L, 1L)
    if (ch == "#") {
      attrs$id <- substring(tok, 2L)
    } else if (ch == ".") {
      attrs$classes <- c(attrs$classes, substring(tok, 2L))
    } else {
      eq <- regexpr("=", tok, fixed = TRUE)[[1L]]
      if (eq > 1L) {
        k <- substr(tok, 1L, eq - 1L)
        v <- substring(tok, eq + 1L)
        if (nchar(v) >= 2L &&
            ((startsWith(v, '"') && endsWith(v, '"')) ||
             (startsWith(v, "'") && endsWith(v, "'")))) {
          v <- substr(v, 2L, nchar(v) - 1L)
        }
        attrs$kv[[k]] <- v
      }
    }
  }
  attrs
}

.report_attr_text <- function(attrs) {
  parts <- character(0)
  if (!is.null(attrs$id) && nzchar(attrs$id)) {
    parts <- c(parts, paste0("#", attrs$id))
  }
  if (length(attrs$classes)) {
    parts <- c(parts, paste0(".", attrs$classes))
  }
  if (length(attrs$kv)) {
    kv_parts <- vapply(names(attrs$kv), function(k) {
      sprintf('%s="%s"', k, attrs$kv[[k]])
    }, character(1L))
    parts <- c(parts, kv_parts)
  }
  paste0("{", paste(parts, collapse = " "), "}")
}

.report_callout_type <- function(attrs) {
  for (cl in attrs$classes) {
    if (startsWith(cl, "callout-")) {
      kind <- substring(cl, 9L)
      if (kind %in% .report_callout_types) return(kind)
    }
  }
  NULL
}

.report_parse_divs <- function(text) {
  make_node <- function(attrs = NULL) {
    e <- new.env(parent = emptyenv())
    e$is_div <- !is.null(attrs)
    e$attrs <- attrs
    e$children <- list()
    e
  }
  root <- make_node()
  stack <- list()
  fence <- NULL
  lines <- .report_split_lines(text)
  open_pat <- "^ {0,3}(:{3,})\\s*(?:\\{([^{}]*)\\}|([^\\s{}:]+))\\s*:*\\s*$"
  close_pat <- "^ {0,3}(:{3,})\\s*$"

  for (line in lines) {
    target <- if (length(stack)) stack[[length(stack)]] else root
    step <- .report_fence_step(line, fence)
    fence <- step$fence
    if (step$is_code) {
      target$children[[length(target$children) + 1L]] <- line
      next
    }
    if (length(stack) && grepl(close_pat, line, perl = TRUE)) {
      stack <- stack[-length(stack)]
      next
    }
    if (grepl(open_pat, line, perl = TRUE)) {
      has_braces <- grepl("^ {0,3}:{3,}\\s*\\{", line, perl = TRUE)
      attrs <- if (has_braces) {
        inner <- sub("^ {0,3}:{3,}\\s*\\{([^{}]*)\\}\\s*:*\\s*$", "\\1", line, perl = TRUE)
        .report_parse_attrs(inner)
      } else {
        cls <- sub("^ {0,3}:{3,}\\s*([^\\s{}:]+)\\s*:*\\s*$", "\\1", line, perl = TRUE)
        list(id = NULL, classes = cls, kv = list())
      }
      div <- make_node(attrs)
      target$children[[length(target$children) + 1L]] <- div
      stack[[length(stack) + 1L]] <- div
      next
    }
    target$children[[length(target$children) + 1L]] <- line
  }
  root$children
}

.report_split_tabs <- function(nodes) {
  n <- length(nodes)
  h_level <- integer(n)
  h_label <- character(n)
  fence <- NULL
  for (i in seq_len(n)) {
    node <- nodes[[i]]
    if (is.environment(node)) next
    step <- .report_fence_step(node, fence)
    fence <- step$fence
    if (!step$is_code && grepl("^ {0,3}#{1,6}(\\s+.*)?$", node, perl = TRUE)) {
      hashes <- sub("^ {0,3}(#{1,6}).*$", "\\1", node, perl = TRUE)
      rest <- sub("^ {0,3}#{1,6}\\s*", "", node, perl = TRUE)
      rest <- sub("\\s*\\{[^{}]*\\}\\s*$", "", rest, perl = TRUE)
      h_level[[i]] <- nchar(hashes)
      h_label[[i]] <- trimws(rest)
    }
  }
  pos <- which(h_level > 0L)
  if (!length(pos)) return(list(pre = nodes, tabs = list()))
  min_lvl <- min(h_level[pos])
  pre <- list()
  tabs <- list()
  for (i in seq_len(n)) {
    if (h_level[[i]] == min_lvl) {
      tabs[[length(tabs) + 1L]] <- list(label = h_label[[i]], body = list())
    } else if (length(tabs)) {
      k <- length(tabs)
      tabs[[k]]$body[[length(tabs[[k]]$body) + 1L]] <- nodes[[i]]
    } else {
      pre[[length(pre) + 1L]] <- nodes[[i]]
    }
  }
  list(pre = pre, tabs = tabs)
}

.report_emit_static_md <- function(nodes) {
  out <- character(0)
  for (node in nodes) {
    if (!is.environment(node)) {
      out <- c(out, node)
      next
    }
    attrs <- node$attrs
    callout <- .report_callout_type(attrs)
    if (!is.null(callout)) {
      title <- attrs$kv[["title"]]
      plain <- list(id = attrs$id, classes = attrs$classes, kv = list())
      head <- if (!is.null(title) && nzchar(title)) c("", paste0("**", title, "**")) else character(0)
      out <- c(out, "", paste0("::: ", .report_attr_text(plain)), head, "",
               .report_emit_static_md(node$children), "", ":::", "")
    } else if ("panel-tabset" %in% attrs$classes) {
      sp <- .report_split_tabs(node$children)
      out <- c(out, .report_emit_static_md(sp$pre))
      for (tab in sp$tabs) {
        out <- c(out, "", paste0("##### ", tab$label), "",
                 .report_emit_static_md(tab$body))
      }
    } else {
      out <- c(out, "", paste0("::: ", .report_attr_text(attrs)), "",
               .report_emit_static_md(node$children), "", ":::", "")
    }
  }
  out
}

# Rewrite Quarto callouts and `.panel-tabset` fenced divs for static reports
# ("simple", "simple_brief") at render time (D132).
.report_static_markdown <- function(text) {
  if (!is.character(text) || !length(text)) return(text)
  vapply(text, function(x) {
    if (is.na(x) || !grepl(":::", x, fixed = TRUE)) return(x)
    had_lead_nl <- startsWith(x, "\n")
    had_trail_nl <- endsWith(x, "\n")
    res <- paste(.report_emit_static_md(.report_parse_divs(x)), collapse = "\n")
    res <- gsub("\n{3,}", "\n\n", res, perl = TRUE)
    if (!had_lead_nl) res <- sub("^\n+", "", res, perl = TRUE)
    if (!had_trail_nl) res <- sub("\n+$", "", res, perl = TRUE)
    else if (!endsWith(res, "\n")) res <- paste0(res, "\n")
    else res <- sub("\n{2,}$", "\n", res, perl = TRUE)
    res
  }, character(1L), USE.NAMES = FALSE)
}

.report_emit_fold_md <- function(nodes) {
  out <- character(0)
  for (node in nodes) {
    if (!is.environment(node)) {
      out <- c(out, node)
      next
    }
    attrs <- node$attrs
    callout <- .report_callout_type(attrs)
    title <- attrs$kv[["title"]]
    if (!is.null(callout) && !is.null(title) && nzchar(title)) {
      out <- c(out, sprintf("<details><summary>%s</summary>", .report_html_escape_text(title)),
               .report_emit_fold_md(node$children), "</details>")
    } else if (!is.null(callout)) {
      plain <- list(id = attrs$id, classes = attrs$classes, kv = list())
      out <- c(out, paste0("::: ", .report_attr_text(plain)),
               .report_emit_fold_md(node$children), ":::")
    } else if ("panel-tabset" %in% attrs$classes) {
      sp <- .report_split_tabs(node$children)
      out <- c(out, .report_emit_fold_md(sp$pre))
      for (tab in sp$tabs) {
        out <- c(out, "", paste0("##### ", tab$label), "",
                 .report_emit_fold_md(tab$body))
      }
    } else {
      out <- c(out, paste0("::: ", .report_attr_text(attrs)),
               .report_emit_fold_md(node$children), ":::")
    }
  }
  out
}

# Rewrite Quarto callouts into `<details>` boxes and `.panel-tabset` divs into
# stacked headings for `"checklist"` reports at render time (D132).
.report_fold_markdown <- function(text) {
  if (!is.character(text) || !length(text)) return(text)
  vapply(text, function(x) {
    if (is.na(x) || !grepl(":::", x, fixed = TRUE)) return(x)
    paste(.report_emit_fold_md(.report_parse_divs(x)), collapse = "\n")
  }, character(1L), USE.NAMES = FALSE)
}

# Sentences stripped from a module's `summary_text` only when rendering brief
# reports ("brief", "simple_brief") so module outputs stay report_type()-free
# (D128).
.report_brief_summary_drop <- list(
  data_check = c(
    paste0(
      "\n- +We grouped the files into [0-9]+ study groups? \\(.*?\\)",
      "(?:, plus [0-9]+ collection-level files? \\(README/ro-crate metadata\\))?",
      "(?:, and [0-9]+ files? reused across studies \\(referenced, not duplicated\\))?\\."
    ),
    paste0(
      "\n- +The study-group step did not get an answer for [0-9]+ files? ",
      "\\(the model request failed\\); (?:it was|they were) grouped by the fallback ",
      "rules instead\\."
    ),
    " We detected demographic columns? for [^.]*\\."
  )
)

.report_brief_summary_text <- function(module, text) {
  pats <- .report_brief_summary_drop[[module %||% ""]]
  if (is.null(pats) || !nzchar(text)) return(text)
  for (pat in pats) {
    text <- gsub(pat, "", text, perl = TRUE)
  }
  text
}
