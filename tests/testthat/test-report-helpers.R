test_that("report_type", {
  expect_true(is.function(metacheck::report_type))
  expect_no_error(helplist <- help(report_type, metacheck))

  # Explicit reset at both ends, not withr::local_options()/on.exit(): this
  # setting is a bare session option report_table()/collapse_section()/the
  # module tabset helpers all read directly, and relying on automatic
  # end-of-test restoration was confirmed to leak "simple" into whichever
  # test happened to run next under this project's actual test runner
  # (devtools::test()) -- reproduced with the plainest possible on.exit()
  # marker, so every test that cares about report_type() now sets it
  # explicitly itself instead of depending on cleanup from the one before it.
  report_type("full")

  expect_equal(report_type(), "full")

  obs <- report_type("simple")
  expect_equal(obs, "simple")
  expect_equal(report_type(), "simple")

  # case-insensitive, and only the first element of a longer vector is used
  obs <- report_type(c("FULL", "simple"))
  expect_equal(obs, "full")
  expect_equal(report_type(), "full")

  # "brief" and "simple_brief" are independent of "simple" (rendering
  # mechanics) -- see report_type()'s own docs for why these are two axes.
  obs <- report_type("brief")
  expect_equal(obs, "brief")
  expect_equal(report_type(), "brief")

  obs <- report_type("simple_brief")
  expect_equal(obs, "simple_brief")
  expect_equal(report_type(), "simple_brief")

  expect_error(report_type("fancy"), "full.*brief.*simple.*simple_brief")

  # a bad value never changes the current setting
  report_type("simple")
  expect_error(report_type("fancy"))
  expect_equal(report_type(), "simple")

  report_type("full")
})

test_that(".report_is_static and .report_is_brief", {
  expect_false(.report_is_static("full"))
  expect_false(.report_is_static("brief"))
  expect_true(.report_is_static("simple"))
  expect_true(.report_is_static("simple_brief"))
  expect_true(.report_is_static("checklist"))

  expect_false(.report_is_brief("full"))
  expect_true(.report_is_brief("brief"))
  expect_false(.report_is_brief("simple"))
  expect_true(.report_is_brief("simple_brief"))
})

test_that(".report_file_tabs keeps a report's per-file tables to a limit", {
  # Explicit reset, as for report_type above (a bare session option)
  old <- getOption("metacheck.report_max_file_tabs")
  on.exit(options(metacheck.report_max_file_tabs = old), add = TRUE)

  options(metacheck.report_max_file_tabs = NULL)
  few <- .report_file_tabs(c("a.csv", "b.csv"))
  expect_equal(as.vector(few), c("a.csv", "b.csv"))
  expect_null(attr(few, "note"))

  many <- .report_file_tabs(sprintf("f%04d.csv", 1:1190))
  expect_length(many, 20)
  expect_equal(as.vector(many)[1:2], c("f0001.csv", "f0002.csv"))
  expect_equal(attr(many, "note"), "*Showing the first 20 of 1190 files.*")

  exactly <- .report_file_tabs(sprintf("f%02d.csv", 1:20))
  expect_length(exactly, 20)
  expect_null(attr(exactly, "note"))

  options(metacheck.report_max_file_tabs = 3)
  expect_length(.report_file_tabs(letters), 3)
  expect_equal(attr(.report_file_tabs(letters), "note"), "*Showing the first 3 of 26 files.*")

  # an unusable setting falls back to 20
  for (bad in list(0, -1, NA, "x", c(1, 2))) {
    options(metacheck.report_max_file_tabs = bad)
    expect_length(suppressWarnings(.report_file_tabs(sprintf("f%02d", 1:30))), 20)
  }
  expect_length(.report_file_tabs(character(0)), 0)
})

test_that(".report_table_limits keeps a report's tables to a size", {
  # Explicit reset, as for report_type above (bare session options)
  opts <- c("metacheck.report_max_rows", "metacheck.report_max_cols",
            "metacheck.report_max_cell_chars")
  old <- options()[opts]
  names(old) <- opts
  on.exit(options(old), add = TRUE)
  options(stats::setNames(vector("list", 3), opts))

  # within the limits: unchanged, no note
  small <- data.frame(a = 1:3, b = c("x", "y", "z"))
  lim <- .report_table_limits(small)
  expect_identical(lim$table, small)
  expect_null(lim$note)

  # 150 rows, 120 columns
  wide <- as.data.frame(matrix(1:(150 * 120), nrow = 150))
  lim <- .report_table_limits(wide)
  expect_equal(dim(lim$table), c(100, 100))
  expect_equal(names(lim$table), names(wide)[1:100])
  expect_equal(lim$table[[1]], 1:100)
  expect_equal(lim$note,
               "*Showing the first 100 of 150 rows and the first 100 of 120 columns.*")

  # long text is cut, a link is left whole, NA stays NA
  long <- strrep("a", 400)
  link <- paste0("<a href='https://osf.io/abcde'>", strrep("b", 400), "</a>")
  txt <- data.frame(t = c(long, link, NA, "short"), stringsAsFactors = FALSE)
  lim <- .report_table_limits(txt)
  expect_equal(lim$table$t[1], paste0(strrep("a", 300), "…"))
  expect_equal(lim$table$t[2], link)
  expect_true(is.na(lim$table$t[3]))
  expect_equal(lim$table$t[4], "short")
  expect_equal(lim$note, "*Cells longer than 300 characters are cut (…).*")

  # a factor column is cut too
  lim <- .report_table_limits(data.frame(f = factor(c(long, "x"))))
  expect_equal(lim$table$f[1], paste0(strrep("a", 300), "…"))

  # blank and repeated column names are kept as they are
  dup <- data.frame(1:120, 1:120, 1:120)
  names(dup) <- c("", "", "x")
  lim <- .report_table_limits(dup)
  expect_equal(names(lim$table), c("", "", "x"))
  expect_equal(nrow(lim$table), 100)

  # the settings
  options(metacheck.report_max_rows = 5, metacheck.report_max_cols = 2,
          metacheck.report_max_cell_chars = 10)
  lim <- .report_table_limits(data.frame(a = 1:6, b = 1:6, c = strrep("c", 20)))
  expect_equal(dim(lim$table), c(5, 2))
  expect_equal(lim$note,
               "*Showing the first 5 of 6 rows and the first 2 of 3 columns.*")
  lim <- .report_table_limits(data.frame(c = strrep("c", 20)))
  expect_equal(lim$table$c, paste0(strrep("c", 10), "…"))

  # an unusable setting falls back to the default
  for (bad in list(0, -1, NA, "x", c(1, 2))) {
    options(metacheck.report_max_rows = bad)
    expect_equal(nrow(.report_table_limits(data.frame(a = 1:150))$table), 100)
  }
})

test_that("scroll_table writes only what the report shows", {
  opts <- c("metacheck.report_max_rows", "metacheck.report_max_cols",
            "metacheck.report_max_cell_chars")
  old <- options()[opts]
  names(old) <- opts
  on.exit(options(old), add = TRUE)
  options(stats::setNames(vector("list", 3), opts))

  big <- data.frame(n = 1:13562, text = strrep("v", 400))
  obs <- scroll_table(big)
  expect_match(obs, "*Showing the first 100 of 13562 rows. Cells longer than 300 characters are cut (…).*",
               fixed = TRUE)
  # the table read back from the report text has the rows shown
  tbl <- .report_extract_tables(obs)[[1]]
  expect_equal(nrow(tbl), 100)
  expect_equal(tbl$text[1], paste0(strrep("v", 300), "…"))

  # a line break in a long cell is cut before it becomes <br>
  obs <- scroll_table(data.frame(t = paste0(strrep("x", 299), "\nmore")))
  tbl <- .report_extract_tables(obs)[[1]]
  expect_equal(tbl$t, paste0(strrep("x", 299), "<br>…"))

  # widths of columns left out are dropped
  obs <- scroll_table(as.data.frame(matrix(1:101, nrow = 1)), rep(10, 101))
  cols_m <- gregexpr('<col style="width:10px"/>', obs, fixed = TRUE)[[1L]]
  expect_equal(length(cols_m), 100L)

  # a table within the limits is written as before, without a note
  expect_false(grepl("Showing the first", scroll_table(data.frame(a = 1:3)), fixed = TRUE))
})

test_that(".report_flagged_bullets", {
  # no report field at all
  expect_equal(.report_flagged_bullets(list(report = NULL)), character(0))

  # report is plain prose with no scroll_table() chunk
  expect_equal(
    .report_flagged_bullets(list(report = "Nothing to see here.")),
    character(0)
  )

  # report contains a scroll_table()-built chunk: the deparsed table is
  # pulled back out and rendered as one bullet per row, one clause per column
  tbl <- data.frame(Text = c("sentence one", "sentence two"),
                    Section = c("Intro", "Results"))
  chunk <- scroll_table(tbl)
  bullets <- .report_flagged_bullets(list(report = c("Some prose.", chunk)))
  expect_length(bullets, 2)
  expect_match(bullets[1], "sentence one", fixed = TRUE)
  expect_match(bullets[1], "Intro", fixed = TRUE)
  expect_match(bullets[2], "sentence two", fixed = TRUE)
  expect_match(bullets[2], "Results", fixed = TRUE)
})

test_that(".report_find_callout finds a script's output by its title (R-1)", {
  title <- function(file) sprintf("Output — %s (errored)", file)
  files <- c("analysis.R", "analysis (1).R", "data[1.R", "a+b.R")

  # the full report writes the title as an attribute, the simple report as a
  # bold line; a file name with brackets or a plus sign is found in both
  for (type in c("brief", "simple_brief")) {
    report_type(type)
    for (file in files) {
      chunk <- collapse_section("````\nboom < 1\n````", title = title(file))
      obs <- .report_find_callout(c("Some prose.", chunk), title(file))
      expect_equal(obs$title, title(file))
      expect_equal(obs$body, "<pre>boom &lt; 1</pre>")
    }

    # two blocks in one string: the block with the asked title is returned
    both <- paste(collapse_section("````\nFIRST\n````", title = title("a.R")),
                  collapse_section("````\nSECOND\n````", title = title("b.R")),
                  sep = "\n")
    expect_equal(.report_find_callout(both, title("b.R"))$body, "<pre>SECOND</pre>")

    # a title that is not there
    expect_null(.report_find_callout(both, title("c.R")))
  }
  report_type("full")
})

test_that("scroll_table emits standalone HTML without R chunks (D75)", {
  expect_true(is.function(metacheck::scroll_table))
  expect_no_error(helplist <- help(scroll_table, metacheck))

  table <- data.frame(uc = LETTERS,
                      lc = letters)
  obs <- scroll_table(table)
  expect_true(grepl("```{=html}", obs, fixed = TRUE))
  expect_false(grepl("```{r", obs, fixed = TRUE))
  expect_true(grepl('class="datatables"', obs, fixed = TRUE))
  expect_true(grepl('data-page-length="2"', obs, fixed = TRUE))

  obs_esc <- scroll_table(data.frame(x = "<script>1</script>"), escape = TRUE)
  expect_true(grepl('data-escape="1"', obs_esc, fixed = TRUE))
  expect_true(grepl("&lt;script&gt;1&lt;/script&gt;", obs_esc, fixed = TRUE))
  expect_false(grepl("<script>1</script>", obs_esc, fixed = TRUE))
  expect_equal(.report_extract_tables(obs_esc)[[1]]$x, "<script>1</script>")

  # vector vs unnamed table version
  table <- data.frame(table = LETTERS)
  colnames(table) <- ""
  obs_table <- scroll_table(table)
  obs_vec <- scroll_table(LETTERS)
  expect_equal(obs_table, obs_vec)
  expect_equal(names(.report_extract_tables(obs_vec)[[1]]), "")

  # set paginate after maxrows
  obs_2 <- scroll_table(1:10)
  obs_10 <- scroll_table(1:10, maxrows = 10)
  expect_true(grepl('data-page-length="2"', obs_2, fixed = TRUE))
  expect_false(grepl("data-page-length=", obs_10, fixed = TRUE))

  # colwidths rendered as self-closing <colgroup><col .../></colgroup>
  obs <- scroll_table(data.frame(a = 1, b = 2), c(.3, .7))
  expect_true(grepl('<colgroup><col style="width:30%"/><col style="width:70%"/></colgroup>',
                    obs, fixed = TRUE))

  obs <- scroll_table(data.frame(a = 1, b = 2, c = 3, d = 4), c(.1, .4))
  expect_true(grepl('<colgroup><col style="width:10%"/><col style="width:40%"/><col/><col/></colgroup>',
                    obs, fixed = TRUE))

  obs <- scroll_table(data.frame(a = 1, b = 2, c = 3, d = 4),
                      c(NA, 200, NA, NA))
  expect_true(grepl('<colgroup><col/><col style="width:200px"/><col/><col/></colgroup>',
                    obs, fixed = TRUE))

  # numbers are aligned to the right by a short class, as every such cell
  # repeats it; the report templates and the interactive tables style it
  num <- scroll_table(data.frame(a = 1.5, b = "x"))
  expect_match(num, '<th class="n">a</th><th>b</th>', fixed = TRUE)
  expect_match(num, '<td class="n">1.5</td><td>x</td>', fixed = TRUE)
  expect_match(.report_datatables_assets(), "table.dataTable .n {", fixed = TRUE)
  for (f in c("_report_checklist.Rmd", "_report_simple.Rmd")) {
    css <- readLines(system.file("templates", f, package = "metacheck"), warn = FALSE)
    expect_true(any(grepl("td.n { text-align: right; }", css, fixed = TRUE)))
  }

  # NA vs empty string, raw HTML spans, and bare '<' round-trip cleanly
  df_rt <- data.frame(
    a_b = c("p < .05", NA, ""),
    issues = c('<span title="tip">msg</span>\n<span title="t2">m2</span>', "ok", "x"),
    stringsAsFactors = FALSE
  )
  obs_rt <- scroll_table(df_rt)
  expect_true(grepl("a_<wbr>b", obs_rt, fixed = TRUE))
  rt <- .report_extract_tables(obs_rt)[[1]]
  expect_equal(names(rt), c("a_b", "issues"))
  expect_equal(rt$a_b[1], "p < .05")
  expect_true(is.na(rt$a_b[2]))
  expect_identical(rt$a_b[3], "")
  expect_match(rt$issues[1], "<br>", fixed = TRUE)

  # an R chunk of the kind scroll_table() wrote before D75 is not run (#854):
  # its code comes from a module's report text, which also quotes the
  # paper's files
  marker <- withr::local_tempfile()
  legacy <- sprintf(paste0(
    "\n```{r}\n#| echo: false\n\n# table data --------------------------------------\n",
    "table <- {writeLines('ran', '%s'); structure(list(x = 'ok'), class = 'data.frame', row.names = 1L)}\n\n",
    "# display table -----------------------------------\nmetacheck::report_table(table, \"auto\", 2, FALSE)\n```\n"),
    gsub("\\", "/", marker, fixed = TRUE))
  expect_length(.report_extract_tables(legacy), 0)
  expect_false(file.exists(marker))
})

test_that("report_table", {
  expect_true(is.function(metacheck::report_table))
  expect_no_error(helplist <- help(report_table, metacheck))

  # explicit, not relied-on cleanup -- see the "report_type" test's own comment
  report_type("full")

  expect_error(report_table(bad_arg))

  # one row
  table <- data.frame(a = 1, b = 2, c = 3, d = 4)
  obs <- report_table(table)
  expect_s3_class(obs, "datatables")
  expect_equal(obs$x$data, table)
  expect_equal(obs$x$options$pageLength, 2)
  expect_equal(obs$x$options$dom, "t")

  # 10 rows, show 2
  table <- data.frame(a = 1:10, b = 21:30)
  obs <- report_table(table)
  expect_equal(obs$x$data, table)
  expect_equal(obs$x$options$pageLength, 2)
  # page buttons and the menu of rows per page (#408)
  expect_equal(obs$x$options$dom, "<'top' lp>")

  # 10 rows, show 10
  table <- data.frame(a = 1:10, b = 21:30)
  obs <- report_table(table, maxrows = 10)
  expect_equal(obs$x$data, table)
  expect_equal(obs$x$options$pageLength, 10)
  expect_equal(obs$x$options$dom, "t")

  # colwidths
  table <- data.frame(a = 1:10, b = 21:30)
  obs <- report_table(table, c(.5, .5))
  expect_equal(obs$x$options$columnDefs[[1]]$width, "50%")
  expect_equal(obs$x$options$columnDefs[[2]]$width, "50%")

  table <- data.frame(a = 1:10, b = 21:30)
  obs <- report_table(table, c(20, 50))
  expect_equal(obs$x$options$columnDefs[[1]]$width, "20px")
  expect_equal(obs$x$options$columnDefs[[2]]$width, "50px")

  table <- data.frame(a = 1:10, b = 21:30)
  colwidths <- c(NA, "4em")
  obs <- report_table(table, colwidths)
  expect_equal(obs$x$options$columnDefs[[1]]$targets, 1)
  expect_equal(obs$x$options$columnDefs[[1]]$width, "4em")

  # a vector is a table of one column without a name (R-11)
  expect_no_error(obs <- report_table(LETTERS))
  expect_equal(obs$x$data[[1]], LETTERS)
  expect_equal(names(obs$x$data), "")

  # a column name may break at "_"; not in an escaped table, where the tag
  # was shown as text (R-11)
  table <- data.frame(a_b = "x")
  expect_equal(names(report_table(table)$x$data), "a_<wbr>b")
  expect_equal(names(report_table(table, escape = TRUE)$x$data), "a_b")
  report_type("simple")
  expect_match(as.character(report_table(table)), "a_<wbr>b", fixed = TRUE)
  obs <- as.character(report_table(table, escape = TRUE))
  expect_false(grepl("wbr", obs, fixed = TRUE))
  expect_match(as.character(report_table(LETTERS)), "<td style=\"text-align:left;\"> Z </td>", fixed = TRUE)
  report_type("full")
})

test_that("report_table in simple mode returns a static table with no JS widget", {
  # explicit, not relied-on cleanup -- see the "report_type" test's own comment
  report_type("simple")

  table <- data.frame(a = 1, b = 2, c = 3, d = 4)
  obs <- report_table(table)
  # knitr::asis_output(), not a DT htmlwidget: no JS dependency at all.
  expect_s3_class(obs, "knit_asis")
  expect_false(inherits(obs, "htmlwidget"))
  txt <- as.character(obs)
  expect_true(grepl("dt-static", txt, fixed = TRUE))
  expect_false(grepl("<script", txt, fixed = TRUE))
  expect_false(grepl("html-widget", txt, fixed = TRUE))

  # escape = FALSE: raw HTML in a cell passes through unescaped
  df_html <- data.frame(x = "a<br>b", stringsAsFactors = FALSE)
  obs <- report_table(df_html, escape = FALSE)
  expect_true(grepl("a<br>b", as.character(obs), fixed = TRUE))

  # escape = TRUE: special characters are escaped, never executed as markup
  df_unsafe <- data.frame(x = "<script>alert(1)</script>", stringsAsFactors = FALSE)
  obs <- report_table(df_unsafe, escape = TRUE)
  txt <- as.character(obs)
  expect_true(grepl("&lt;script&gt;", txt, fixed = TRUE))
  expect_false(grepl("<script>alert", txt, fixed = TRUE))

  # colwidths applied as a <colgroup>, not DT columnDefs
  table <- data.frame(a = 1:3, b = 4:6)
  obs <- report_table(table, colwidths = c(100, 0.5))
  txt <- as.character(obs)
  # written self-closed: Pandoc reads a bare <col> as left open, which broke
  # the simple report's page <div> (#497)
  expect_true(grepl('<col style="width:100px"/>', txt, fixed = TRUE))
  expect_true(grepl('<col style="width:50%"/>', txt, fixed = TRUE))

  # a table within maxrows renders with no scroll box at all
  small <- data.frame(x = 1:3)
  obs <- report_table(small, maxrows = 10)
  expect_false(grepl("max-height", as.character(obs), fixed = TRUE))

  # a table over maxrows gets a scroll box, but every row is still present
  # (unlike the full-report widget, nothing is hidden behind JS pagination)
  big <- data.frame(x = 1:50)
  obs <- report_table(big, maxrows = 10)
  txt <- as.character(obs)
  expect_true(grepl("max-height", txt, fixed = TRUE))
  expect_equal(lengths(regmatches(txt, gregexpr("<tr>", txt))), 51) # 50 rows + header

  # a pathologically large table is truncated with a visible note, so one
  # huge table cannot make the report unboundedly large
  max_rows <- metacheck:::.report_table_simple_max_rows
  huge <- data.frame(x = seq_len(max_rows + 100))
  obs <- report_table(huge, maxrows = 10)
  txt <- as.character(obs)
  expect_true(grepl(
    sprintf("Showing the first %d of %d rows", max_rows, max_rows + 100),
    txt
  ))
  expect_equal(lengths(regmatches(txt, gregexpr("<tr>", txt))), max_rows + 1)

  # the option metacheck.report_max_rows raises the cap when set above it
  # (R-15), and does not lower it when set below
  withr::local_options(metacheck.report_max_rows = max_rows + 50)
  txt <- as.character(report_table(huge, maxrows = 10))
  expect_true(grepl(
    sprintf("Showing the first %d of %d rows", max_rows + 50, max_rows + 100),
    txt
  ))
  withr::local_options(metacheck.report_max_rows = max_rows + 200)
  txt <- as.character(report_table(huge, maxrows = 10))
  expect_false(grepl("Showing the first", txt, fixed = TRUE))
  expect_equal(lengths(regmatches(txt, gregexpr("<tr>", txt))), max_rows + 101)
  withr::local_options(metacheck.report_max_rows = 10)
  txt <- as.character(report_table(huge, maxrows = 10))
  expect_true(grepl(sprintf("Showing the first %d of", max_rows), txt))

  report_type("full")
})

test_that("collapse_section", {
  expect_true(is.function(metacheck::collapse_section))
  expect_no_error(helplist <- help(collapse_section, metacheck))

  # explicit, not relied-on cleanup -- see the "report_type" test's own comment
  report_type("full")

  expect_error(collapse_section())
  expect_error(collapse_section("a", callout = "d"))

  text <- "hello"
  obs <- collapse_section(text)
  expect_true(grepl("callout-tip", obs))

  obs <- collapse_section(text, callout = "warning")
  expect_true(grepl("callout-warning", obs))
})

test_that("collapse_section is report_type-independent and rewrites at render time (D132)", {
  # explicit, not relied-on cleanup -- see the "report_type" test's own comment
  report_type("full")
  full_obs <- collapse_section("hello", title = "How It Works")

  report_type("simple")
  # Module-time helper always emits canonical callout regardless of report_type().
  expect_identical(collapse_section("hello", title = "How It Works"), full_obs)

  # Static render rewrites the callout: title becomes visible bold text and
  # Quarto-only title/collapse attributes are removed.
  obs <- metacheck:::.report_static_markdown(full_obs)
  expect_false(grepl('title="How It Works"', obs, fixed = TRUE))
  expect_true(grepl("**How It Works**", obs, fixed = TRUE))
  expect_true(grepl("callout-tip", obs, fixed = TRUE))
  expect_false(grepl('collapse="true"', obs, fixed = TRUE))

  obs_warn <- metacheck:::.report_static_markdown(
    collapse_section("hello", callout = "warning")
  )
  expect_true(grepl("callout-warning", obs_warn, fixed = TRUE))

  # Tabsets rewrite to stacked ##### headings; code fences inside divs are untouched.
  tab_md <- paste(
    "::: {.panel-tabset}",
    "## first.csv",
    "```",
    "::: {.callout-tip title=\"Literal\"}",
    "## not a tab",
    "```",
    "## second.csv",
    "Body two.",
    ":::",
    sep = "\n\n"
  )
  static_tab <- metacheck:::.report_static_markdown(tab_md)
  expect_false(grepl("panel-tabset", static_tab, fixed = TRUE))
  expect_match(static_tab, "##### first.csv", fixed = TRUE)
  expect_match(static_tab, "##### second.csv", fixed = TRUE)
  expect_match(static_tab, '::: {.callout-tip title="Literal"}', fixed = TRUE)
  expect_match(static_tab, "## not a tab", fixed = TRUE)

  report_type("full")
})

test_that("plural", {
  expect_true(is.function(metacheck::plural))
  expect_no_error(helplist <- help(plural, metacheck))

  s0 <- plural(0)
  expect_equal(s0, "s")
  s1 <- plural(1)
  expect_equal(s1, "")
  s2 <- plural(2)
  expect_equal(s2, "s")

  s0 <- plural(0, "is", "are")
  expect_equal(s0, "are")
  s1 <- plural(1, "is", "are")
  expect_equal(s1, "is")
  s2 <- plural(2, "is", "are")
  expect_equal(s2, "are")
})

test_that("link", {
  expect_true(is.function(metacheck::link))
  expect_no_error(helplist <- help(link, metacheck))

  obs <- link("https://google.com")
  exp <- "<a href='https://google.com' target='_blank'>google.com</a>"
  expect_equal(obs, exp)

  obs <- link("http://google.com")
  exp <- "<a href='http://google.com' target='_blank'>google.com</a>"
  expect_equal(obs, exp)

  obs <- link("https://google.com", "Google")
  exp <- "<a href='https://google.com' target='_blank'>Google</a>"
  expect_equal(obs, exp)

  obs <- link("https://google.com", "Google", FALSE)
  exp <- "<a href='https://google.com'>Google</a>"
  expect_equal(obs, exp)

  url <- c("https://google.com", "https://scienceverse.org")
  text <- c("Google", "Scienceverse")
  obs <- link(url, text, FALSE)
  exp <- c("<a href='https://google.com'>Google</a>",
           "<a href='https://scienceverse.org'>Scienceverse</a>")
  expect_equal(obs, exp)

  url <- c(NA, "https://scienceverse.org")
  text <- c("Google", "Scienceverse")
  obs <- link(url, text, FALSE)
  exp <- c(NA,
           "<a href='https://scienceverse.org'>Scienceverse</a>")
  expect_equal(obs, exp)
})

test_that("format_ref", {
  expect_true(is.function(metacheck::format_ref))
  expect_no_error(helplist <- help(format_ref, metacheck))

  a <- bibentry(
    bibtype = "Article",
    title = "Trustworthy but not lust-worthy: Context-specific effects of facial resemblance",
    author = person(c("L.", "M."), "DeBruine"),
    journal = "Proceedings of the Royal Society B: Biological Sciences",
    year = 2005,
    volume = 272,
    number = 1566,
    pages = "919--922",
    doi = "10.1098/rspb.2004.3003"
  )

  b <- bibentry(
    bibtype = "Article",
    title = "Improving transparency, falsifiability, and rigor by making hypothesis tests machine-readable",
    author = c(
      person("D.", "Lakens"),
      person(c("L.", "M."), "DeBruine")
    ),
    journal = "Advances in Methods and Practices in Psychological Science",
    year = 2021,
    volume = 4,
    number = 2,
    pages = "2515245920970949",
    doi = "10.1177/2515245920970949"
  )

  exp_a <- "DeBruine LM (2005). &ldquo;Trustworthy but not lust-worthy: Context-specific effects of facial resemblance.&rdquo; <em>Proceedings of the Royal Society B: Biological Sciences</em>, <b>272</b>(1566), 919&ndash;922. <a href=\"https://doi.org/10.1098/rspb.2004.3003\">doi:10.1098/rspb.2004.3003</a>."
  exp_b <- "Lakens D, DeBruine LM (2021). &ldquo;Improving transparency, falsifiability, and rigor by making hypothesis tests machine-readable.&rdquo; <em>Advances in Methods and Practices in Psychological Science</em>, <b>4</b>(2), 2515245920970949. <a href=\"https://doi.org/10.1177/2515245920970949\">doi:10.1177/2515245920970949</a>."

  # NOTE: when you run this manually,
  # you get a mismatch with the obs having fancy quotes!

  obs_a <- format_ref(a)
  expect_equal(exp_a, obs_a)
  obs_b <- format_ref(b)
  expect_equal(exp_b, obs_b)

  bib <- c(a, b)
  obs <- format_ref(bib)
  exp <- c(exp_a, exp_b)
  expect_equal(obs, exp)

  ## handles bibtex
  bib <- toBibtex(a)
  obs <- format_ref(bib)
  expect_equal(obs, exp_a)

  bib <- toBibtex(c(a, b))
  obs <- format_ref(bib)
  expect_equal(obs, exp)

  # handles bibtex text
  bib <- toBibtex(a) |> as.character() |> paste(collapse = "\n")
  obs <- format_ref(bib)
  expect_equal(obs, exp_a)

  # non-bibtex text
  bib <- exp_a
  obs <- format_ref(bib)
  expect_equal(obs, exp_a)

  bib <- c("help", "me")
  obs <- format_ref(bib)
  expect_equal(obs, bib)
})

test_that("format_ref's help examples run and format every reference (E-9)", {
  # the example format_ref(paper$bib$ref[1:2]) gave the text "NULL": a
  # paper's bib table has no column ref
  rd <- system.file("man", "format_ref.Rd", package = "metacheck")
  skip_if(!nzchar(rd), "the help files are only in the source folder")
  ex <- withr::local_tempfile(fileext = ".R")
  tools::Rd2ex(rd, ex)
  env <- new.env(parent = environment())
  shown <- list()
  for (e in parse(ex)) {
    # citation("metacheck") warns when the package is loaded from its folder
    v <- suppressWarnings(withVisible(eval(e, env)))
    if (v$visible) shown <- c(shown, list(v$value))
  }
  expect_gt(length(shown), 0)
  for (s in shown) {
    expect_type(s, "character")
    expect_false(any(s %in% c("NULL", "")))
    expect_true(all(grepl("<em>", s)))
  }
})

test_that("link(type = 'doi') gives no link for a missing DOI (U8)", {
  # sprintf() made NA into a link to https://doi.org/NA
  expect_true(is.na(link(c("10.1/x", NA), type = "doi")[2]))
})

test_that("scroll_table sanitizes bare '<', table-closing tags, and scripts while keeping inline HTML (D75)", {
  df <- data.frame(
    expr = c("p<alpha", "x<y and y>z", "</table><tr class=\"odd\"><td>fake</td></tr>",
             "<script>alert(1)</script>"),
    html = c('<span title="tip">ok</span>', '<a href="https://example.org">link</a>',
             "<b>bold</b><br><i>it</i>", "plain"),
    stringsAsFactors = FALSE
  )
  md <- scroll_table(df, escape = FALSE)
  expect_false(grepl("<script>", md, fixed = TRUE))
  expect_true(grepl("&lt;script>", md, fixed = TRUE))
  expect_true(grepl('<span title="tip">ok</span>', md, fixed = TRUE))
  expect_true(grepl('<a href="https://example.org">link</a>', md, fixed = TRUE))

  # Extraction must not drop the table on bare `<alpha` or cell `</table>`
  tbls <- metacheck:::.report_extract_tables(md)
  expect_length(tbls, 1L)
  expect_equal(nrow(tbls[[1L]]), 4L)
  expect_equal(tbls[[1L]]$expr[1L], "p<alpha")
  expect_equal(tbls[[1L]]$expr[2L], "x<y and y>z")
  expect_equal(tbls[[1L]]$expr[3L], '</table><tr class="odd"><td>fake</td></tr>')
  expect_equal(tbls[[1L]]$expr[4L], "<script>alert(1)</script>")

  # Static conversion must not truncate at literal `</table>` or strip cell `<tr class="odd">`
  static_md <- metacheck:::.report_html_tables_static(md)
  expect_true(grepl('<table class="dt-static"', static_md, fixed = TRUE))
  expect_true(grepl("&lt;/table>&lt;tr class=\"odd\">", static_md, fixed = TRUE))
  expect_true(grepl("plain</td></tr></tbody></table>", static_md, fixed = TRUE))
  # Balanced <div> count in the converted block
  n_open <- length(regmatches(static_md, gregexpr("<div\\b", static_md, perl = TRUE))[[1L]])
  n_close <- length(regmatches(static_md, gregexpr("</div>", static_md, fixed = TRUE))[[1L]])
  expect_equal(n_open, n_close)
})

test_that(".report_fold_markdown escapes HTML in <summary> titles and checklist fields fold callouts", {
  md <- '::: {.callout-note collapse="true" title="a < b & `c`"}\nBody text.\n:::'
  folded <- metacheck:::.report_fold_markdown(md)
  expect_true(grepl("<summary>a &lt; b &amp; &#96;c&#96;</summary>", folded, fixed = TRUE))

  chk <- list(
    id = "chk1", title = "Check 1", section = "general", status = "fix",
    found = md, todo = "", why = "", note = "", details = "",
    details_title = "Details"
  )
  blk <- metacheck:::.checklist_block(chk)
  expect_true(grepl("<details><summary>a &lt; b &amp; &#96;c&#96;</summary>", blk, fixed = TRUE))
  expect_false(grepl("callout-note", blk, fixed = TRUE))

  row_chk <- list(
    id = "chk2", title = "Check 2", section = "general", status = "fine",
    found = md, todo = "", why = "", note = "", details = "",
    details_title = "Details"
  )
  row_md <- metacheck:::.checklist_row(row_chk)
  expect_true(grepl("<details><summary>a &lt; b &amp; &#96;c&#96;</summary>", row_md, fixed = TRUE))
  expect_false(grepl("callout-note", row_md, fixed = TRUE))
})

test_that(".report_table_limits keeps the text another cell of the row flags (#846)", {
  opts <- c("metacheck.report_max_rows", "metacheck.report_max_cols",
            "metacheck.report_max_cell_chars")
  old <- options()[opts]
  names(old) <- opts
  on.exit(options(old), add = TRUE)
  options(stats::setNames(vector("list", 3), opts))

  # a sentence of 800 characters with its p-value at character 400
  p <- "p = .049"
  sentence <- paste0(strrep("a", 399), p, strrep("b", 800 - 399 - nchar(p)))
  lim <- .report_table_limits(data.frame(Text = p, Sentence = sentence))
  shown <- lim$table$Sentence
  expect_match(shown, p, fixed = TRUE)
  expect_true(startsWith(shown, "…"))
  expect_true(endsWith(shown, "…"))
  expect_equal(nchar(gsub("…", "", shown)), 300)
  expect_equal(lim$table$Text, p)
  expect_equal(lim$note, "*Cells longer than 300 characters are cut (…).*")

  # near the end: the last 300 characters, cut only at the start
  end <- paste0(strrep("a", 495), "p<.01")
  lim <- .report_table_limits(data.frame(t = "p<.01", s = end))
  expect_equal(lim$table$s, paste0("…", substr(end, 201, 500)))

  # already within the first 300 characters: cut as before
  early <- paste0("p = .03 ", strrep("c", 400))
  lim <- .report_table_limits(data.frame(t = "p = .03", s = early))
  expect_equal(lim$table$s, paste0(substr(early, 1, 300), "…"))

  # a key of fewer than 3 characters, or one the cell does not hold, is not used
  long <- paste0(strrep("d", 350), "xy", strrep("d", 50))
  lim <- .report_table_limits(data.frame(t = c("xy", "zzz"), s = c(long, long)))
  expect_equal(lim$table$s, rep(paste0(strrep("d", 300), "…"), 2))

  # the order of the columns does not matter, and a factor column is used too
  lim <- .report_table_limits(data.frame(Sentence = sentence, Text = factor(p)))
  expect_match(lim$table$Sentence, p, fixed = TRUE)
})

test_that(".report_inert_code makes what knitr would run inert (#854)", {
  zw <- "\u200b"
  inert <- .report_inert_code
  # inline code, also inside a fenced block
  expect_equal(inert("a `r 1 + 1` b"), paste0("a `", zw, "r 1 + 1` b"))
  expect_equal(inert("`r#x`"), paste0("`", zw, "r#x`"))
  expect_equal(inert("`{r} 1 + 1`"), paste0("`", zw, "{r} 1 + 1`"))
  expect_equal(inert("````\n`r intercept` = 1\n````"),
               paste0("````\n`", zw, "r intercept` = 1\n````"))
  # chunk headers of any engine, indented or quoted
  for (h in c("```{r}", "``` {bash}", "> ```{python}", "````{r, echo=FALSE}", "  ```{r label}"))
    expect_false(grepl(knitr::all_patterns$md$chunk.begin, inert(h), perl = TRUE))
  # the reader sees the same characters
  txt <- "x `r stop()` y\n```{r}\nstop()\n```\n``` {bash}\nls\n```"
  expect_equal(gsub(zw, "", inert(txt), fixed = TRUE), txt)
  # left as they are: tables, code blocks without braces, attributes, `r`
  same <- c("```{=html}\n<table></table>\n```", "```r\nx <- 1\n```", "`code`{.class}",
            "the letter `r`", "no code here")
  for (x in same) expect_equal(inert(x), x)
  expect_equal(inert(character(0)), character(0))

  # knitr runs nothing of it
  marker <- gsub("\\", "/", withr::local_tempfile(), fixed = TRUE)
  code <- sprintf("writeLines('ran', '%s')", marker)
  rmd <- paste0("Inline `r ", code, "` and\n\n````\n```{r}\n", code, "\n```\n````\n\n```{r}\n", code, "\n```\n")
  out <- knitr::knit(text = inert(rmd), quiet = TRUE, envir = new.env())
  expect_false(file.exists(marker))
  expect_match(out, "writeLines", fixed = TRUE)
})

test_that(".report_inert_code makes Quarto's shortcodes inert for a page Quarto builds", {
  inert <- function(x) .report_inert_code(x, quarto = TRUE)
  expect_equal(inert("a {{< env HOME >}} b"), "a {{{< env HOME >}}} b")
  expect_equal(inert("`{{< include /etc/passwd >}}.csv`"), "`{{{< include /etc/passwd >}}}.csv`")
  # without spaces, and spread over lines
  expect_equal(inert("{{<env X>}}"), "{{{<env X>}}}")
  expect_equal(inert("{{< env\nX >}}"), "{{{< env\nX >}}}")
  # the shortcodes of metacheck's own template stay; others of the same kind do not
  own <- c("version {{< meta metacheck.version >}}  ", "Created: {{< meta metacheck.report-created >}}  ")
  expect_equal(inert(own), own)
  expect_equal(inert(paste(own[1], "{{< env X >}}")), paste(own[1], "{{{< env X >}}}"))
  expect_equal(inert("{{< meta title >}}"), "{{{< meta title >}}}")
  # text without a shortcode is not touched, nor is any text for other pages
  same <- c("if (a > b) {x}}", "f(x) >}} y", "{{ mustache }}", "no code here")
  expect_equal(inert(same), same)
  expect_equal(.report_inert_code("a {{< env HOME >}} b"), "a {{< env HOME >}} b")
  expect_equal(inert(character(0)), character(0))
  # the page of a full report is made so, the others are not
  paper <- test_paper()
  paper$info$title <- "A title {{< env HOME >}}"
  withr::with_options(list(metacheck.report_type = "full"),
    expect_match(report_qmd(list(), paper), "{{{< env HOME >}}}", fixed = TRUE))
  withr::with_options(list(metacheck.report_type = "simple"),
    expect_match(report_qmd(list(), paper), "A title {{< env HOME >}}", fixed = TRUE))

  # Quarto shows the text and puts in no value and no file
  skip_on_cran()
  skip_if_not_installed("quarto")
  skip_if(is.null(tryCatch(quarto::quarto_path(), error = function(e) NULL)), "Quarto is not installed")
  dir <- withr::local_tempdir()
  writeLines("CONTENT_OF_THE_FILE", file.path(dir, "secret.txt"))
  qmd <- c("---", "title: \"t\"", "subtitle: \"s {{< env MC_SHORTCODE_TEST >}}\"", "format: html", "---", "",
           "Inline `{{< env MC_SHORTCODE_TEST >}}.csv` and plain {{< env\nMC_SHORTCODE_TEST >}}.", "",
           "````", "{{< include secret.txt >}}", "{{<env MC_SHORTCODE_TEST>}}", "````", "",
           "{{< meta title >}}")
  writeLines(inert(paste(qmd, collapse = "\n")), file.path(dir, "page.qmd"), useBytes = TRUE)
  withr::local_envvar(MC_SHORTCODE_TEST = "VALUE_OF_THE_VARIABLE")
  quarto::quarto_render(file.path(dir, "page.qmd"), quiet = TRUE)
  html <- paste(readLines(file.path(dir, "page.html"), warn = FALSE), collapse = "\n")
  expect_false(grepl("VALUE_OF_THE_VARIABLE", html, fixed = TRUE))
  expect_false(grepl("CONTENT_OF_THE_FILE", html, fixed = TRUE))
  expect_match(html, "{{&lt; include secret.txt &gt;}}", fixed = TRUE)
  # and without the change both are put in: the test tests what it should
  writeLines(paste(qmd, collapse = "\n"), file.path(dir, "open.qmd"), useBytes = TRUE)
  quarto::quarto_render(file.path(dir, "open.qmd"), quiet = TRUE)
  open <- paste(readLines(file.path(dir, "open.html"), warn = FALSE), collapse = "\n")
  expect_match(open, "VALUE_OF_THE_VARIABLE", fixed = TRUE)
  expect_match(open, "CONTENT_OF_THE_FILE", fixed = TRUE)
})

test_that(".report_table_limits truncates HTML diff cells without breaking tags", {
  opts <- c("metacheck.report_max_rows", "metacheck.report_max_cols",
            "metacheck.report_max_cell_chars")
  old <- options()[opts]
  names(old) <- opts
  on.exit(options(old), add = TRUE)
  options(metacheck.report_max_cell_chars = 40L)

  # raw length > 40 because of style attributes, but visible length <= 40: kept whole
  short_vis <- '<b>title:</b> <del style="color:#c00">old</del> <ins style="color:#1a7f37">new</ins>'
  lim1 <- .report_table_limits(data.frame(d = short_vis, stringsAsFactors = FALSE))
  expect_equal(lim1$table$d, short_vis)
  expect_null(lim1$note)

  # visible length > 40: cut cleanly with closing </del> before end of cell
  long_vis <- paste0('<b>title:</b> <del style="color:#c00">', strrep("word ", 20), '</del>')
  lim2 <- .report_table_limits(data.frame(d = long_vis, stringsAsFactors = FALSE))
  expect_match(lim2$table$d, "\u2026</del>$")
  expect_false(grepl("<del[^>]*\u2026", lim2$table$d))
  expect_match(lim2$note, "Cells longer than 40 characters are cut", fixed = TRUE)

  # literal "<" and ">" comparisons are NOT treated as HTML tags
  cmp_cell <- paste0("<b>t:</b> p < .05 and q > 2 <del>", strrep("a", 40), "</del>")
  lim3 <- .report_table_limits(data.frame(d = cmp_cell, stringsAsFactors = FALSE))
  expect_match(lim3$table$d, "\u2026</del>$")
  expect_false(grepl("</<", lim3$table$d, fixed = TRUE))

  # entity-only plain cells are not cut mid-entity
  ent_cell <- paste0(strrep("x", 38), "&amp;&amp;more")
  lim4 <- .report_table_limits(data.frame(d = ent_cell, stringsAsFactors = FALSE))
  expect_equal(lim4$table$d, paste0(strrep("x", 38), "&amp;&amp;\u2026"))
})

test_that("scroll_table cuts sentences later than other cells with maxchars (#957)", {
  op <- options(metacheck.report_max_cell_chars = NULL)
  withr::defer(options(op))

  s <- paste0(strrep("word ", 100), "end")
  expect_match(scroll_table(data.frame(a = s)), "Cells longer than 300 characters are cut", fixed = TRUE)
  long <- scroll_table(data.frame(a = s), maxchars = 1000)
  expect_no_match(long, "are cut", fixed = TRUE)
  expect_match(long, s, fixed = TRUE)
  expect_match(scroll_table(data.frame(a = strrep(s, 3)), maxchars = 1000),
               "Cells longer than 1000 characters are cut", fixed = TRUE)
  # a higher number set by the reader is kept
  options(metacheck.report_max_cell_chars = 5000)
  expect_no_match(scroll_table(data.frame(a = strrep(s, 3)), maxchars = 1000), "are cut", fixed = TRUE)
})
