test_that("read_stat_tables reads Jupyter notebook outputs", {
  skip_if_not_installed("xml2")
  skip_if_not_installed("rvest")

  file_path <- test_path("fixtures", "notebooks", "notebook_python.ipynb")
  tabs <- read_stat_tables(file_path)

  expect_type(tabs, "list")
  expect_true(length(tabs) > 0)

  # Every element has the same shape the JASP/jamovi paths return, so all
  # downstream consumers work unchanged — except a parsed statistic line
  # (see below), which additionally carries `call_fn` (the Python result
  # class, e.g. "TtestResult"), the same extra field read_r_output() attaches
  # for R console output, and for the same reason: it lets stato_type_column()
  # disambiguate a bare "statistic" header.
  for (tb in tabs) {
    expect_true(all(c("analysis", "title", "data", "table_index") %in% names(tb)))
    expect_s3_class(tb$data, "data.frame")
  }

  # table_index is a 1-based ordinal across the whole document.
  expect_equal(vapply(tabs, `[[`, integer(1), "table_index"),
               seq_along(tabs))

  # The HTML output is parsed as a real table (not as text), through the same
  # .stat_table_parse() the JASP/jamovi HTML path uses.
  html_tab <- Filter(function(x) "t" %in% names(x$data), tabs)
  expect_length(html_tab, 1)
  expect_equal(names(html_tab[[1]]$data), c("cond", "t", "df", "p"))
  expect_equal(html_tab[[1]]$data$t, c("3.41", "2.07"))

  # The cell is identified by number and execution count (a notebook has no
  # heading to use the way a JASP analysis does).
  expect_match(html_tab[[1]]$analysis, "^Cell [0-9]+")

  # A printed test result ("TtestResult(statistic=..., pvalue=..., df=...)")
  # is parsed into a real statistic/pvalue/df table (via .ipynb_stat_line(),
  # the same "name [(df)] op value" fragment parser read_r_output() uses on R
  # console output) rather than kept as opaque text — a single "text" column
  # has no header stat_results_long() can type, so leaving it as text would
  # silently drop the statistic from the extracted output entirely.
  stat_tab <- Filter(function(x) "statistic" %in% names(x$data), tabs)
  expect_length(stat_tab, 1)
  expect_equal(stat_tab[[1]]$call_fn, "TtestResult")
  expect_equal(as.character(stat_tab[[1]]$data$statistic), "4.8977")
  expect_equal(as.character(stat_tab[[1]]$data$pvalue), "0.00007")
  expect_equal(as.character(stat_tab[[1]]$data$df), "22")

  # The call_fn round-trips through stat_results_long() into a real STATO
  # type (.STATO_BY_CALL's "ttestresult" entry): a bare "statistic" header
  # has no type on its own (unlike R's "t", which .STATO_MAP recognises
  # directly), so without call_fn this would fall back to an untyped nominal
  # label instead of Student's t-statistic.
  long <- stat_results_long(tabs, source_file = "notebook_python.ipynb")
  stat_row <- long[long$statistic == "statistic", ]
  expect_equal(nrow(stat_row), 1)
  expect_equal(stat_row$stato_iri,
              "http://purl.obolibrary.org/obo/STATO_0000176")
})


test_that(".ipynb_stat_line parses scipy result classes beyond TtestResult", {
  # Confirmed to actually occur across two independent Zenodo samples (170 +
  # 51 real notebooks: one from a generic "jupyter notebook" search, one
  # targeted at scipy.stats/statsmodels/pingouin) -- these six classes plus
  # TtestResult (covered above) are what was actually observed, not a guess
  # at scipy's full API. Examples are the REAL text these notebooks printed,
  # including newer numpy's "np.float64(...)"-wrapped scalars, which
  # .ipynb_strip_numpy_scalars() must unwrap before the shared
  # "name op value" fragment pattern (.r_stat_pattern(), R/r-output.R) can
  # match -- confirmed as a real gap: half the TtestResult/LinregressResult/
  # Ttest_indResult occurrences in the sample used this newer repr, and
  # without the strip they silently fell back to unparsed raw text.
  linreg <- .ipynb_stat_line(
    "LinregressResult(slope=np.float64(11.474329080951929), intercept=np.float64(46.43030811550318), rvalue=np.float64(0.4052714777933583), pvalue=np.float64(0.004269632365840751), stderr=np.float64(3.8162))")
  expect_length(linreg, 1)
  expect_equal(linreg[[1]]$call_fn, "LinregressResult")
  expect_equal(as.character(linreg[[1]]$data$slope), "11.474329080951929")
  expect_equal(as.character(linreg[[1]]$data$stderr), "3.8162")

  ttest_ind <- .ipynb_stat_line(
    "Ttest_indResult(statistic=np.float64(5.324149292705737), pvalue=np.float64(3.6340850924488865e-07))")
  expect_length(ttest_ind, 1)
  expect_equal(ttest_ind[[1]]$call_fn, "Ttest_indResult")

  mwu <- .ipynb_stat_line("MannwhitneyuResult(statistic=1949.0, pvalue=0.0013180093601592962)")
  kruskal <- .ipynb_stat_line("KruskalResult(statistic=4.552258064516124, pvalue=0.10268091290330437)")
  wilcoxon <- .ipynb_stat_line("WilcoxonResult(statistic=0.0, pvalue=0.001953125)")
  kstest <- .ipynb_stat_line("KstestResult(statistic=1.0, pvalue=0.0, statistic_location=1683.95, statistic_sign=-1)")
  for (r in list(mwu = mwu, kruskal = kruskal, wilcoxon = wilcoxon, kstest = kstest)) {
    expect_length(r, 1)
    expect_true("statistic" %in% names(r[[1]]$data))
  }

  # Each class's "statistic" resolves to its OWN distinct STATO/metacheck
  # type via .STATO_BY_CALL, not a shared/generic one -- the whole point of
  # keying by call_fn rather than the (identical, ambiguous) bare header.
  long <- stat_results_long(c(linreg, ttest_ind, mwu, kruskal, wilcoxon, kstest),
                            source_file = "test.ipynb")
  # Each result contributes exactly one "statistic"/"slope" row here, so
  # filtering on the resolved label alone identifies it.
  expect_equal(long$stato_iri[long$row_label == "" & long$statistic == "slope"],
              "http://purl.obolibrary.org/obo/STATO_0000656")
  mwu_row <- long[long$statistic == "statistic" &
                    grepl("mannWhitneyU", long$stato_iri), ]
  expect_equal(nrow(mwu_row), 1)
  kruskal_row <- long[long$statistic == "statistic" &
                        grepl("kruskalWallisH", long$stato_iri), ]
  expect_equal(nrow(kruskal_row), 1)
  wilcoxon_row <- long[long$statistic == "statistic" &
                        grepl("wilcoxonV", long$stato_iri), ]
  expect_equal(nrow(wilcoxon_row), 1)
  kstest_row <- long[long$statistic == "statistic" &
                       grepl("kolmogorovSmirnovD", long$stato_iri), ]
  expect_equal(nrow(kstest_row), 1)
  # kstest's newer auxiliary fields have no verified STATO/metacheck term and
  # stay untyped nominal labels (never dropped, never guessed).
  expect_true(any(long$statistic == "statistic_location" & long$stato_iri == ""))
})


test_that(".ipynb_stat_table parses statsmodels .summary() coefficient tables", {
  # Real statsmodels OLS Regression Results output (confirmed the MOST common
  # real-world pattern in a Zenodo sample: 39/51 sampled notebooks call
  # smf.ols, 30 call sm.OLS -- far more than any bare *Result() repr). The
  # SAME fixed-width shape R's own summary(lm) prints, parsed by the shared
  # .r_output_tables() (R/r-output.R) once its "---" divider (which sits
  # BETWEEN header and data here, unlike R's own footnote-only placement) is
  # recognised -- see that function's own comment on the fix this needed.
  summary_text <- c(
    "                            OLS Regression Results",
    "==============================================================================",
    "Dep. Variable:         Square Footage   R-squared:                       0.844",
    "Model:                            OLS   Adj. R-squared:                  0.834",
    "Method:                 Least Squares   F-statistic:                     84.18",
    "=============================================================================================",
    "                                coef    std err          t      P>|t|      [0.025      0.975]",
    "---------------------------------------------------------------------------------------------",
    "const                      -4.62e+04   4449.507    -10.384      0.000    -5.5e+04   -3.74e+04",
    "Number of Occupants        -188.2184     20.093     -9.367      0.000    -228.118    -148.318")

  tabs <- .ipynb_stat_table(summary_text)
  # Two DIFFERENT shapes in this one block, both real results now: the
  # coefficient table (header "coef  std err  t  P>|t|  ...", recognised by
  # that header set) AND the key-value header block above it ("Dep.
  # Variable: ... R-squared: 0.844  Model: OLS  Adj. R-squared: 0.834 ...",
  # two label:value pairs per line -- a shape .r_output_tables() cannot parse
  # at all, so .ipynb_stat_kv() extracts it separately). Manuscript-
  # reportable model-fit statistics (R², F-statistic, ...) that were
  # previously not extracted at all.
  expect_length(tabs, 2)
  coef_tab <- Filter(function(t) "coef" %in% names(t$data), tabs)[[1]]
  kv_tab   <- Filter(function(t) "R-squared" %in% names(t$data), tabs)[[1]]

  expect_true(all(c("coef", "std err", "t", "P>|t|") %in% names(coef_tab$data)))
  expect_equal(nrow(coef_tab$data), 2)
  expect_equal(as.character(coef_tab$data$coef), c("-4.62e+04", "-188.2184"))

  # The key-value block's own descriptive/categorical fields (Dep. Variable's
  # NAME, Model class, Method name) are metadata, not statistics, and are
  # dropped rather than kept as untyped columns -- see .ipynb_stat_kv()'s own
  # comment on why: they would otherwise pollute every OTHER statistic's
  # row_label via stat_results_long()'s all-text-column concatenation.
  expect_false(any(c("Dep. Variable", "Model", "Method") %in% names(kv_tab$data)))
  expect_equal(as.character(kv_tab$data$`R-squared`), "0.844")

  long <- stat_results_long(tabs, source_file = "test.ipynb")
  const_row <- long[long$row_label == "const", ]
  expect_equal(const_row$stato_iri[const_row$statistic == "coef"],
              "http://purl.obolibrary.org/obo/STATO_0000471")
  expect_equal(const_row$stato_iri[const_row$statistic == "std err"],
              "http://purl.obolibrary.org/obo/STATO_0000037")
  expect_equal(const_row$stato_iri[const_row$statistic == "t"],
              "http://purl.obolibrary.org/obo/STATO_0000176")
  expect_equal(const_row$stato_iri[const_row$statistic == "P>|t|"],
              "http://purl.obolibrary.org/obo/STATO_0000700")
  # The key-value block's row_label is empty (single-row result, nothing to
  # key by) -- confirmed as a real bug this exact way before the metadata
  # columns were dropped (they were being concatenated into every row_label).
  kv_rows <- long[long$statistic %in% c("R-squared", "Adj. R-squared", "F-statistic"), ]
  expect_true(all(kv_rows$row_label == ""))
  expect_equal(kv_rows$stato_iri[kv_rows$statistic == "R-squared"],
              "http://purl.obolibrary.org/obo/STATO_0000564")
  expect_equal(kv_rows$stato_iri[kv_rows$statistic == "Adj. R-squared"],
              "https://scienceverse.org/schema/metacheck/statistics/adjustedRSquared")
  expect_equal(kv_rows$stato_iri[kv_rows$statistic == "F-statistic"],
              "http://purl.obolibrary.org/obo/STATO_0000282")

  # A block with no recognisable coefficient-table header AND no statsmodels
  # key-value shape (plain prose) yields NULL, so the caller falls back to
  # raw text rather than fabricating a table.
  expect_null(.ipynb_stat_table(c("This model fit the data reasonably well.")))
})


test_that(".ipynb_stat_kv extracts statsmodels' full key-value header block", {
  # All fields from a real statsmodels OLS .summary(), confirmed stable
  # across two independently-sampled Zenodo notebooks (an energy-consumption
  # OLS and an export/democracy panel-data OLS) -- same field set and layout
  # both times.
  summary_text <- c(
    "Dep. Variable:         Square Footage   R-squared:                       0.844",
    "Model:                            OLS   Adj. R-squared:                  0.834",
    "Method:                 Least Squares   F-statistic:                     84.18",
    "Date:                Mon, 10 Mar 2025   Prob (F-statistic):           2.16e-35",
    "Time:                        01:17:53   Log-Likelihood:                -1000.9",
    "No. Observations:                 100   AIC:                             2016.",
    "Df Residuals:                      93   BIC:                             2034.",
    "Df Model:                           6",
    "Covariance Type:            nonrobust")

  kv <- .ipynb_stat_kv(summary_text)
  expect_equal(kv$title, "Model fit statistics")
  d <- kv$data
  expect_equal(as.character(d$`R-squared`), "0.844")
  expect_equal(as.character(d$`Adj. R-squared`), "0.834")
  expect_equal(as.character(d$`F-statistic`), "84.18")
  expect_equal(as.character(d$`Prob (F-statistic)`), "2.16e-35")
  expect_equal(as.character(d$`Log-Likelihood`), "-1000.9")
  expect_equal(as.character(d$`No. Observations`), "100")
  expect_equal(as.character(d$AIC), "2016.")
  expect_equal(as.character(d$`Df Residuals`), "93")
  expect_equal(as.character(d$BIC), "2034.")
  # Descriptive/categorical metadata is dropped (see .ipynb_stat_table()'s
  # own test for why); "Df Model" (a predictor COUNT, not a real degrees-of-
  # freedom or estimate quantity) is deliberately kept but stays untyped.
  expect_false(any(c("Dep. Variable", "Model", "Method", "Date", "Time",
                     "Covariance Type") %in% names(d)))
  expect_true("Df Model" %in% names(d))

  long <- stat_results_long(list(kv), source_file = "test.ipynb")
  expect_equal(long$stato_iri[long$statistic == "Log-Likelihood"],
              "http://purl.obolibrary.org/obo/STATO_0000550")
  expect_equal(long$stato_iri[long$statistic == "No. Observations"],
              "http://purl.obolibrary.org/obo/STATO_0000088")
  expect_equal(long$stato_iri[long$statistic == "AIC"],
              "http://purl.obolibrary.org/obo/STATO_0000325")
  expect_equal(long$stato_iri[long$statistic == "BIC"],
              "http://purl.obolibrary.org/obo/STATO_0000327")
  expect_equal(long$stato_iri[long$statistic == "Df Residuals"],
              "http://purl.obolibrary.org/obo/STATO_0000069")
  expect_equal(long$stato_iri[long$statistic == "Df Model"], "")

  # Prose with NO statsmodels-shaped key-value pairs (gated on Model/Method
  # both present, statsmodels' own two universal fields across every model
  # type) yields NULL rather than misreading arbitrary "Word: value" text.
  expect_null(.ipynb_stat_kv(c("This model fit the data reasonably well.")))
  expect_null(.ipynb_stat_kv(c("Dep. Variable: Square Footage   R-squared: 0.844")))
})


test_that("read_stat_tables filters notebook output noise", {
  skip_if_not_installed("xml2")
  skip_if_not_installed("rvest")

  file_path <- test_path("fixtures", "notebooks", "notebook_python.ipynb")
  tabs <- read_stat_tables(file_path)
  all_text <- unlist(lapply(tabs, function(x)
    if (identical(names(x$data), "text")) x$data$text else character(0)))

  # matplotlib's figure repr is machinery, not a result. In a 30-notebook
  # corpus sample these were 129 of 383 text outputs.
  expect_false(any(grepl("Figure size", all_text)))
})


test_that(".ipynb_is_noise drops machinery but keeps statistics", {
  # Known noise shapes, all measured in the real corpus.
  expect_true(.ipynb_is_noise("<Figure size 432x288 with 1 Axes>"))
  expect_true(.ipynb_is_noise("plot without title"))
  expect_true(.ipynb_is_noise("<AxesSubplot: xlabel='cond'>"))
  expect_true(.ipynb_is_noise("0%|          | 0/200 [00:00<?, ?it/s]"))
  expect_true(.ipynb_is_noise(
    c("/opt/py/scipy/stats/_continuous_distns.py:6832: RuntimeWarning: overflow",
      "  return np.exp(x)")))
  expect_true(.ipynb_is_noise(""))

  # Real output must survive, including a complete test at full precision --
  # exactly what match_reported_output() exists to match.
  expect_false(.ipynb_is_noise(
    "TtestResult(statistic=4.897732993778993, pvalue=6.750826167315465e-05, df=22)"))
  expect_false(.ipynb_is_noise(
    c("       T  dof alternative     p-val", "  4.898   22   two-sided  0.00007")))
  expect_false(.ipynb_is_noise(
    "Generalized linear mixed model fit by maximum likelihood (Laplace)"))
})


test_that("read_stat_tables handles notebooks with no usable output", {
  skip_if_not_installed("xml2")
  skip_if_not_installed("rvest")

  # An R-kernel notebook: its stdout is a real result, parsed into a
  # statistic table (t/df/p-value) via the same one-line fragment parser as
  # the Python case above, rather than left as opaque text.
  r_nb <- test_path("fixtures", "notebooks", "notebook_r.ipynb")
  r_tabs <- read_stat_tables(r_nb)
  expect_true(length(r_tabs) > 0)
  r_stat_tab <- Filter(function(x) "t" %in% names(x$data), r_tabs)
  expect_length(r_stat_tab, 1)
  expect_equal(as.character(r_stat_tab[[1]]$data$t), "2.8134")
  expect_equal(as.character(r_stat_tab[[1]]$data$df), "47.2")
  expect_equal(as.character(r_stat_tab[[1]]$data$`p-value`), "0.007123")

  # Valid JSON that is not a notebook -> empty list, not an error (the same
  # contract the archive paths honour).
  bad <- withr::local_tempfile(fileext = ".ipynb")
  writeLines('{"foo": 1}', bad)
  expect_equal(read_stat_tables(bad), list())

  # A notebook stripped of outputs (nbstripout) yields nothing.
  stripped <- withr::local_tempfile(fileext = ".ipynb")
  jsonlite::write_json(
    list(cells = list(list(cell_type = "code", source = list("x = 1"),
                           outputs = list())),
         nbformat = 4L),
    stripped, auto_unbox = TRUE)
  expect_equal(read_stat_tables(stripped), list())

  expect_error(read_stat_tables("no_such_file.ipynb"), "File not found")
})


test_that(".r_output_tables stays fast on a long print that is not a table (#483)", {
  # A printed data frame with no numeric column: every row looks like a
  # header, so each row used to start a fresh scan of the rest of the print
  # (quadratic: 384 s for 1,000 rows, hours for 10,000). Now about 3 s.
  set.seed(1)
  m <- 1000
  df <- data.frame(site    = sample(c("Donana", "Gorbea"), m, TRUE),
                   plot    = paste0("plot", sample(1:40, m, TRUE)),
                   species = sample(c("Bombus terrestris", "Apis mellifera"), m, TRUE),
                   date    = format(as.Date("2021-04-01") + sample(0:90, m, TRUE)))
  lines <- utils::capture.output(print(df, row.names = FALSE))
  t <- system.time(tabs <- .r_output_tables(lines))[["elapsed"]]
  expect_lt(t, 30)
  expect_length(tabs, 0)

  # A table printed directly after such a print (no blank line) is still
  # found. Its header has digits ("[0.025  0.975]"), so it lies INSIDE the
  # rejected block, and its "---" divider is the line that ended that block:
  # the start just before the divider must be scanned afresh, not treated as
  # a block with no data.
  sm <- c("                 coef    std err          t      P>|t|      [0.025      0.975]",
          "------------------------------------------------------------------------------",
          "const          1.2345      0.123     10.037      0.000       0.989       1.480",
          "x1             0.5000      0.050     10.000      0.000       0.400       0.600")
  tabs2 <- .r_output_tables(c(lines[1:40], sm))
  expect_length(tabs2, 1)
  expect_equal(tabs2[[1]]$data$coef, c("1.2345", "0.5000"))
  # the same table twice, each after a text-only print
  expect_length(.r_output_tables(c(lines[1:40], sm, lines[1:40], sm)), 2)

  # a block with trailing significance codes still parses as before
  sig <- c("            Estimate Std. Error t value Pr(>|t|)    ",
           "(Intercept)   0.1234     0.0456   2.706  0.00912 ** ",
           "x             0.5678     0.1234   4.601 2.07e-05 ***")
  tabs3 <- .r_output_tables(c(lines[1:20], sig))
  expect_length(tabs3, 1)
  expect_equal(tabs3[[1]]$data[["Pr(>|t|)"]], c("0.00912", "2.07e-05"))
})

test_that("read_stat_tables of a path that is not a zip has no tables (U137)", {
  # unzip() gives NULL for it, and basename(NULL) stopped
  f <- withr::local_tempfile(fileext = ".jasp"); writeLines("not a zip", f)
  expect_equal(read_stat_tables(f), list())
  expect_equal(read_stat_tables(withr::local_tempdir()), list())
})

test_that("R output: a '+' output line stays output, and an untitled result takes the source label (U139, U140)", {
  # every line starting with ">" or "+" counted as statement text, so
  # "Formula:" was lost; cur_title started as NA, which %||% did not replace
  ch <- .r_echo_chunks(c("> summary(m)", "Formula:", "+ y ~ x", "Estimate 1.2"),
                       code_lines = "summary(m)")
  expect_equal(ch[[1]]$output, c("Formula:", "+ y ~ x", "Estimate 1.2"))
  o <- .r_output_oneline("t = 2.31, df = 28, p-value = 0.028", source_label = "analysis.R")
  expect_equal(o[[1]]$analysis, "analysis.R")
})

test_that("stat_output_validate reads a JSON string (U136)", {
  # fromJSON() could not read the text connection, so every JSON string was
  # "Input is not valid JSON."
  v <- stat_output_validate('{"a": 1}')
  expect_false(any(grepl("not valid JSON", v$issues)))
  expect_true(any(grepl("not valid JSON", stat_output_validate("not json")$issues)))
})

test_that(".norm_value counts the exponent in a number's decimals (U143)", {
  # 1.5e-05 had 1 decimal, so its tolerance of 0.05 matched almost any small value
  expect_equal(.norm_value("1.5e-05")$dec, 6L)
  expect_equal(.norm_value("0.03")$dec, 2L)
  expect_equal(.norm_value("2.5E+03")$dec, 0L)
})

test_that(".norm_value reads scientific notation as papers write it (#642)", {
  # "1.8 x 10 -6" was 1.8, so a reported p never matched its own output
  expect_equal(.norm_value("1.8 \u00d7 10 -6")$num, 1.8e-6)
  expect_equal(.norm_value("1.8 \u00d7 10 -6")$dec, 7L)
  expect_equal(.norm_value("2.2\u00c210 \u00c016")$num, 2.2e-16)
  expect_equal(.norm_value("\u22120.32")$num, -0.32)
  expect_equal(.norm_value("1.5 x 10^3")$num, 1500)
  # 10 to a power with nothing before it only for a p-value: elsewhere it
  # can be a range
  expect_equal(.norm_value("10 -15", ten_power = TRUE)$num, 1e-15)
  expect_equal(.norm_value("< 10 -15", ten_power = TRUE)$censored, "<")
  expect_equal(.norm_value("10-15")$num, NA_real_)
  # unchanged
  expect_equal(.norm_value("2 x 10")$num, 2)
  expect_equal(.norm_value("< 2.2e-16")$num, 2.2e-16)
  expect_equal(.norm_value("1,234")$num, 1234)
})

test_that("stat tables: a row without content is dropped, and fields are read by exact name (U141)", {
  # a short empty row became an NA row, and tb$line read tb$line_seq
  h <- xml2::read_html(paste0('<table><tr><th>Name</th><th>t</th></tr>',
                              '<tr><td>A</td><td>2.1</td></tr><tr><td></td></tr><tr></tr>',
                              '<tr><td>B</td><td>1.1</td></tr></table>'))
  parsed <- .stat_table_parse(xml2::xml_find_first(h, "//table"))
  expect_equal(parsed$data$Name, c("A", "B"))
  ids <- .stat_result_ids(list(list(line_seq = 3L, analysis = "x")), "f.R")
  expect_false(grepl("l3", ids))
})

test_that("an Mplus section header at the end, or right before another, has no lines (U147)", {
  # (h + 1):end counted down and gave NA or the next header
  x <- c("", "MODEL RESULTS", "a 1", "", "TECHNICAL OUTPUT")
  s <- .mplus_sections(x)
  expect_equal(s[[2]]$lines, character(0))
  expect_true(is.na(.mplus_syntax_lines(c("x", "INPUT INSTRUCTIONS"))))
})

test_that("SMCL: hex characters, literal braces and a huge dup count (U146)", {
  # {c 0x41} was read as decimal, {c -(} {c )-} were dropped, and a {dup}
  # count outside the integer range made the column NA
  expect_equal(.smcl_render_line("{c 0x41}BC"), "ABC")
  expect_equal(.smcl_render_line("x {c -(}a{c )-} y"), "x {a} y")
  expect_equal(.smcl_render_line("{dup 99999999999:-}{col 10}|"), "          |")
})

test_that("statistics ids: NA source, no repeated prefix, both underscores trimmed (U138)", {
  expect_equal(.stat_sanitize_id("_abc_"), "abc")
  expect_equal(.stat_result_ids(list(list(analysis = "x")), NA_character_), "result_x")
  expect_equal(.stat_test_id(list(), "odd name.spv", "odd_name_spv_t3_r1", "a"), "odd_name_spv_t3_a")
})

test_that("a printed block with a backslash in it is split without recycled rows", {
  # formatC() miscounted a line with a backslash, so the lines had different
  # lengths and rbind() recycled them ("number of columns of result is not a
  # multiple of vector length"); from a notebook's matplotlib output
  lines <- c("(<AxesSubplot:xlabel='Group', ylabel='$\\itE. coli$ units per 100mL'>,",
             " [<statannot.StatResult.StatResult at 0x11dd7bdd0>,",
             "  <statannot.StatResult.StatResult at 0x11dd48ad0>])")
  expect_no_warning(.r_output_tables(lines))
  # (also the splitter of the Mplus reader)
  expect_no_warning(.stata_split_block(lines))
})

test_that("code settings and row numbers are not stored as statistics (#648)", {
  # the one-line reader takes a name only when it is a statistic as a whole:
  # scale1, size, width and res only began like one
  r <- .r_output_oneline(c("t = 2.34, df = 48, p-value = 0.02", "SD = 0.41, SE = 0.05",
                           "scale1 = 10000; width = 1480, res = 300, size = 3"), "s.R")
  nm <- names(r[[1]]$data)
  expect_true(all(c("t", "df", "p-value", "SD", "SE") %in% nm))
  expect_false(any(c("scale1", "width", "res", "size") %in% nm))
  # a column of row numbers under a default name is not a statistic; nor,
  # since #648 (K8e), is any column without a header (V1, V3) or with a number
  # as its header, unless that names a statistic: in 118 runs these held
  # 55,599 stored values, none typed as a statistic
  tb <- list(list(analysis = "a", title = NA, data = data.frame(grp = c("Human", "AI"), V1 = c("1", "2"),
                                                                 M = c("3.36", "4.08"))),
             list(analysis = "b", title = NA, data = data.frame(V1 = c("5", "7"), t = c("2.1", "3.3"),
                                                                `0.61` = c("1", "2"), check.names = FALSE)))
  long <- stat_results_long(tb)
  expect_false(any(long$analysis == "a" & long$statistic == "V1"))
  expect_false(any(long$statistic %in% c("V1", "0.61")))
  expect_equal(long$value[long$analysis == "b" & long$statistic == "t"], c("2.1", "3.3"))
  # a numbered listing of more than 20 rows that names no statistic is data
  big <- data.frame(V1 = as.character(1:25), subjID = as.character(rep(1:5, 5)), gain = as.character(1:25 / 10))
  expect_equal(nrow(stat_results_long(list(list(analysis = "d", title = NA, data = big)))), 0)
  big$t <- "2.1"
  expect_gt(nrow(stat_results_long(list(list(analysis = "d", title = NA, data = big)))), 0)
  # the memory table of gc() and dev.off()'s "null device 1" are not results
  expect_true(.r_is_preview_call("gc()") && .r_is_preview_call("grDevices::dev.off()"))
  expect_false(.r_is_preview_call("summary(m)"))
})

test_that("kable tables, metafor's marked columns and lavaan's blocks are read (#648)", {
  rd <- function(x) stat_results_long(read_r_output(x))
  # knitr::kable()'s pipe and simple formats, read as a printed data frame is
  pipe <- c("|term      | estimate| p.value|", "|:---------|--------:|-------:|",
            "|condition |   -0.231|   0.008|", "|age       |    0.044|   0.000|")
  simple <- c("term         estimate   p.value", "----------  ---------  --------",
              "condition       -0.231     0.008", "age              0.044     0.000")
  for (x in list(pipe, simple)) {
    l <- rd(x)
    expect_equal(l$value[l$row_label == "condition" & l$statistic == "estimate"], "-0.231")
    expect_equal(sort(unique(l$statistic)), c("estimate", "p.value"))
  }
  # metafor's superscript mark keeps the columns in place
  mf <- c("Model Results:", "",
          "estimate      se    tval  df    pval\u00b9   ci.lb\u00b9   ci.ub\u00b9      ",
          "  0.3201  0.0482  6.6466  11  <.0001  0.2141  0.4261  *** ")
  l <- rd(mf)
  expect_equal(l$value[l$statistic == "ci.lb"], "0.2141")
  expect_equal(.stat_family("tval"), "t")
  # lavaan: a block of "label  value" lines, and a table with group lines
  lv <- c("Model Test User Model:", "                                                      ",
          "  Test statistic                                24.361",
          "  Degrees of freedom                                 8",
          "  P-value (Chi-square)                           0.002", "",
          "User Model versus Baseline Model:", "",
          "  Comparative Fit Index (CFI)                    0.975", "",
          "Latent Variables:",
          "                   Estimate  Std.Err  z-value  P(>|z|)",
          "  visual =~                                           ",
          "    x1                1.000                           ",
          "    x2                0.559    0.105    5.301    0.000")
  l <- rd(lv)
  expect_equal(l$value[l$statistic == "Chi-square"], "24.361")
  expect_equal(l$value[l$statistic == "p" & l$analysis == "Model Test User Model"], "0.002")
  expect_equal(l$value[l$statistic == "CFI"], "0.975")
  expect_equal(l$value[l$row_label == "x2" & l$statistic == "z-value"], "5.301")
  # a printed table's rows are no "label  value" lines
  expect_equal(nrow(rd(c("   ", "     0  1", "  a 13  7", "  b 11  9"))[grepl("^a", rd(c("   ", "     0  1", "  a 13  7", "  b 11  9"))$statistic), ]), 0L)
})

test_that("Stata and Mplus values get a statistic type (S-2)", {
  # a table with a `syntax` field was taken as an .spv table, which has no
  # column headers to type; the Stata and Mplus readers set that field too
  o <- withr::local_tempfile(fileext = ".out")
  writeLines(c("Mplus VERSION 8.8", "", "INPUT INSTRUCTIONS", "", "  MODEL: f BY y1 y2;", "", "MODEL RESULTS", "",
               "                                                    Two-Tailed",
               "                    Estimate       S.E.  Est./S.E.    P-Value", "",
               " F        BY",
               "    Y1                 0.900      0.100      9.000      0.000",
               "    Y2                 0.832      0.093      8.946      0.000", ""), o)
  l <- stat_results_long(import_mplus_output(o), source_file = "m.out")
  expect_equal(nrow(l), 8L)
  expect_true(all(nzchar(l$stato_label)))
  expect_equal(unique(l$stato_label[l$statistic == "Estimate"]), "estimate")
  expect_equal(unique(l$stato_label[l$statistic == "S.E."]), "standard error of the mean")

  # an .spv table is still typed by the cells of its "Statistics" column
  spv <- list(list(analysis = "T-Test", title = "One-Sample Test", syntax = "T-TEST.", is_chart = FALSE,
                   data = structure(data.frame(Statistics = c("t", "df", "Sig. (2-tailed)"), Variables = "score",
                                               value = c("2.31", "40", "0.026")),
                                    spv_row_dims = "Variables", spv_col_dims = "Statistics")))
  l <- stat_results_long(spv, source_file = "x.spv")
  expect_equal(l$statistic, c("t", "df", "Sig. (2-tailed)"))
  expect_equal(l$stato_label, c("t-statistic", "number of degrees of freedom", "p-value"))
})

test_that("p-values, means and interval bounds of common outputs have their family (S-3)", {
  expect_equal(.stat_family(c("pearson_p.value", "spearman_p.value", "p.value", "p_value", "pvalue")), rep("p", 5))
  expect_equal(.stat_family(c("mean of x", "mean in group a")), c("mean", "mean"))
  # the paired t-test's estimate is a mean difference, not a group mean
  expect_equal(.stat_family(c("mean of the differences", "mean difference")), c("meandiff", "meandiff"))
  expect_equal(.stat_family(c("lower", "Lower Bound", "ci.lower", "lower.CL", "lb", "lowerCI")), rep("ci_lower", 6))
  expect_equal(.stat_family(c("upper", "Upper Bound", "ci.upper", "upper.CL", "ub", "upperCI", "ciUpp")), rep("ci_upper", 7))
  # a name that only contains such a word keeps its family
  expect_equal(.stat_family(c("pearson_estimate", "mean difference", "upper limit", "lower quartile")),
               c("r", "meandiff", "ci", "ci"))

  reported <- function(...) {
    tt <- data.frame(paper_id = "p", test_no = 1L, text_id = 1L, sentence = "s")
    tt$components <- I(list(list(...)))
    tt
  }
  comp <- function(name, value, pos) list(name = name, comp = "=", value = value, df = NA, sentence_pos = pos)
  # effsize::cohen.d() prints the bounds as "lower" and "upper"
  cd <- c("Cohen's d", "", "d estimate: 0.1811285 (negligible)", "95 percent confidence interval:",
          "    lower     upper ", "-0.760357  1.122614 ")
  long <- stat_results_long(read_r_output(cd), source_file = "c.R")
  m <- match_reported_output(reported(comp("d", "0.18", 1L), comp("95% CI", "[-0.76, 1.12]", 2L)), long, evidence = "any")
  expect_equal(m$n_matched, 3L)
  # JASP names the p-value of a correlation "pearson_p.value"
  long <- data.frame(source_file = "a.jasp", test_id = "a_a1_x", analysis = "Correlation", row_label = "x - y",
                     statistic = c("pearson_estimate", "pearson_p.value", "sample.size"),
                     value = c("0.4512", "0.0031", "40"))
  m <- match_reported_output(reported(comp("r", ".45", 1L), comp("p", ".003", 2L)), long)
  expect_equal(m$n_matched, 2L)
  expect_true(m$found)
})

test_that("a reported 'p < .001' matches an output cell written '< .001' (S-4)", {
  # the cell was read as 0.001, and 0.001 is not below 0.001
  long <- data.frame(source_file = "a.jasp", test_id = "a_a1_x", analysis = "T", row_label = "x",
                     statistic = c("t", "df", "p"), value = c("4.512", "38", "< .001"))
  reported <- function(p_value) {
    tt <- data.frame(paper_id = "p", test_no = 1L, text_id = 1L, sentence = "s")
    tt$components <- I(list(list(
      list(name = "t", comp = "=", value = "4.51", df = "(38)", sentence_pos = 1L),
      list(name = "p", comp = "<", value = p_value, df = NA, sentence_pos = 2L))))
    tt
  }
  expect_equal(match_reported_output(reported(".001"), long)$n_matched, 3L)
  expect_equal(match_reported_output(reported(".01"), long)$n_matched, 3L)
  # the cell may hold .0005, so a smaller reported bound is not shown by it
  expect_equal(match_reported_output(reported(".0001"), long)$n_matched, 2L)
  # a cell with the value itself is compared as before
  long$value[3] <- "0.0004"
  expect_equal(match_reported_output(reported(".001"), long)$n_matched, 3L)
  long$value[3] <- "0.001"
  expect_equal(match_reported_output(reported(".001"), long)$n_matched, 2L)
})

test_that("a sentence's statistics go to the analysis where most of them fit (S-5)", {
  # two analyses share t = 2.31 to two decimals; the sentence was assigned to
  # the first, where only t fits, and its df, p and d were split off
  long <- rbind(
    data.frame(source_file = "a.R", test_id = "a_l10_1", analysis = "t", row_label = "",
               statistic = c("t", "df", "p"), value = c("2.3099", "38", "0.5120")),
    data.frame(source_file = "a.R", test_id = "a_l20_1", analysis = "t", row_label = "",
               statistic = c("t", "df", "p", "d"), value = c("2.3102", "40", "0.0261", "0.7312")))
  tt <- data.frame(paper_id = "p", test_no = 1L, text_id = 1L, sentence = "s")
  tt$components <- I(list(list(
    list(name = "t", comp = "=", value = "2.31", df = "(40)", sentence_pos = 1L),
    list(name = "p", comp = "=", value = ".026", df = NA, sentence_pos = 2L),
    list(name = "d", comp = "=", value = "0.73", df = NA, sentence_pos = 3L))))
  m <- match_reported_output(tt, long)
  expect_equal(nrow(m), 1L)
  expect_equal(m$n_matched, 4L)
  expect_true(m$found)
})

test_that("the same R statement on several lines keeps each line (S-6)", {
  # every t.test(a) got the line of the first, so their results shared one id
  code <- c("a <- rnorm(20)", "t.test(a)", "a <- a + 5", "t.test(a)", "a <- a + 5", "t.test(a)")
  out <- c("> a <- rnorm(20)", "> t.test(a)", "t = 0.82578, df = 19, p-value = 0.4192",
           "> a <- a + 5", "> t.test(a)", "t = 21.95, df = 19, p-value = 5.6e-15",
           "> a <- a + 5", "> t.test(a)", "t = 43.07, df = 19, p-value < 2.2e-16")
  ch <- .r_echo_chunks(out, code)
  expect_equal(vapply(ch, function(x) x$line, 1L), c(2L, 4L, 6L))
  l <- stat_results_long(read_r_output(out, "s.R", code_lines = code), source_file = "s.R")
  expect_equal(length(unique(l$test_id[l$statistic == "t"])), 3L)
  # a statement that stands once in the code and is echoed again keeps its line
  ch <- .r_echo_chunks(c("> f(1)", "[1] 1", "> g(2)", "[1] 2", "> f(1)", "[1] 1"), c("f(1)", "g(2)"))
  expect_equal(vapply(ch, function(x) x$line, 1L), c(1L, 2L, 1L))
})

test_that(".norm_value reads a decimal comma and a dash as minus sign (S-8)", {
  # "0,05" was 5, "12,5" was 125, "1.234,5" was 1.2345, an en dash gave NA
  expect_equal(.norm_value("0,05")$num, 0.05)
  expect_equal(.norm_value("0,05")$dec, 2L)
  expect_equal(.norm_value("12,5")$num, 12.5)
  expect_equal(.norm_value("-,5")$num, -0.5)
  expect_equal(.norm_value("1.234,5")$num, 1234.5)
  expect_equal(.norm_value("1.234,5")$dec, 1L)
  expect_equal(.norm_value("< 0,001")$num, 0.001)
  expect_equal(.norm_value(enc2utf8("\u20130.16"))$num, -0.16)
  expect_equal(.norm_value(enc2utf8("\u2014 .16"))$num, -0.16)
  # a comma that separates thousands is still removed
  expect_equal(.norm_value("1,234")$num, 1234)
  expect_equal(.norm_value("1,234.5")$num, 1234.5)
  expect_equal(.norm_value("12,345,678")$num, 12345678)
  expect_equal(.norm_value("-0.16")$num, -0.16)
  # a cell of a table in the paper that begins with the minus sign or an en
  # dash was dropped before it was read
  cells <- .table_typed_cells(list(c("Variable", "r"), c("x", enc2utf8("\u22120.16")), c("y", enc2utf8("\u20130.25"))), "")
  vals <- unlist(lapply(cells, function(row) vapply(row, function(cl) cl$value, 1)))
  expect_equal(vals, c(-0.16, -0.25))
})

test_that("Stata: list rows are output, 1,234 is one number, Prob > F is a p-value (S-9)", {
  f <- withr::local_tempfile(fileext = ".smcl")
  writeLines(c(
    "{smcl}", "{com}. list make price in 1/3", "",
    "{txt}     {c TLC}{hline 22}{c TRC}", "     {c |} make           price {c |}", "     {c LT}{hline 22}{c RT}",
    "  1. {c |} {res}AMC Concord    4,099 {txt}{c |}", "  2. {c |} {res}AMC Pacer      4,749 {txt}{c |}",
    "  3. {c |} {res}AMC Spirit     3,799 {txt}{c |}", "     {c BLC}{hline 22}{c BRC}", "",
    "{com}. foreach v in a b {", "  2. display \"`v'\"", "  3. }", "{res}a", "b",
    "{com}. regress price mpg", "",
    "{txt}      Source {c |}       SS           df       MS      Number of obs   ={res}     1,234",
    "{txt}{hline 13}{c +}{hline 34}   F(1, 1232)      = {res}    20.26",
    "{txt}       Model {c |} {res} 139449474         1   139449474   {txt}Prob > F        ={res}    0.0000",
    "{txt}    Residual {c |} {res} 495615923        72  6883554.48   {txt}R-squared       ={res}    0.2196", ""), f)
  ch <- .smcl_command_chunks(.smcl_render(readLines(f)))
  # the rows "  1. | AMC Concord ..." were taken as lines of the command
  expect_equal(ch[[1]]$command, "list make price in 1/3")
  expect_equal(sum(grepl("AMC", ch[[1]]$output)), 3L)
  # the numbered lines of a block of commands still belong to the command
  expect_equal(ch[[2]]$command, "foreach v in a b { display \"`v'\" }")
  expect_equal(ch[[2]]$output, c("a", "b"))
  l <- stat_results_long(import_stata_smcl(f), source_file = "x.smcl")
  l <- l[grepl("regress", l$analysis) | l$statistic %in% c("obs", "F", "p", "R-squared"), ]
  expect_equal(l$value[l$statistic == "obs"], "1234")
  expect_equal(l$value[l$statistic == "F"], "20.26")
  expect_equal(l$value[l$statistic == "p"], "0.0000")
})

test_that("Mplus: 999.000 for a fixed parameter is no test statistic or p-value (S-10)", {
  o <- withr::local_tempfile(fileext = ".out")
  writeLines(c("Mplus VERSION 8.8", "", "INPUT INSTRUCTIONS", "", "  MODEL: f BY y1 y2;", "", "MODEL RESULTS", "",
               "                                                    Two-Tailed",
               "                    Estimate       S.E.  Est./S.E.    P-Value", "",
               " F        BY",
               "    Y1                 1.000      0.000    999.000    999.000",
               "    Y2                 0.832      0.093      8.946      0.000", ""), o)
  l <- stat_results_long(import_mplus_output(o), source_file = "m.out")
  expect_false(any(l$value == "999.000"))
  expect_equal(l$value[l$row_label == "F BY Y1"], c("1.000", "0.000"))
  expect_equal(l$value[l$row_label == "F BY Y2"], c("0.832", "0.093", "8.946", "0.000"))
})

test_that(".norm_num reads a vector as .norm_value reads each value (S-12)", {
  vals <- c("4.512", "38", "< .001", "<2e-16", ".05", "-0.3", "1,234", "1,234.5", "0,05", "1.234,5", "\u22120.16",
            "NaN", "abc", "", NA, "1.8 x 10 -6", "2.2e-16", "12%", "0.05*", " > .05")
  expect_identical(.norm_num(vals), unname(vapply(vals, function(x) .norm_value(x)$num, numeric(1))))
  expect_identical(.norm_num(character(0)), numeric(0))
  # a table with a combined df cell and a repeated header keeps its form
  tb <- list(list(analysis = "Anova", title = "Anova", line = 2L, line_seq = 1L, call_fn = "aov_car",
                  data = data.frame(Effect = c("a", "b"), df = c("2, 560", "1, 280"), F = c("3.1", "4.2"),
                                    F = c("1", "2"), check.names = FALSE)))
  l <- stat_results_long(tb, "p", "a.R")
  expect_s3_class(l, "data.frame", exact = TRUE)
  expect_equal(l$statistic, rep(c("df1", "df2", "F", "F"), 2))
  expect_equal(l$value, c("2", "560", "3.1", "1", "1", "280", "4.2", "2"))
  expect_equal(anyDuplicated(l$result_id), 0L)
  expect_equal(length(unique(l$test_id)), 2L)
})

# the values of a stat_output_json() document as a table, one row per value
.json_values <- function(doc) {
  rows <- list()
  for (a in doc$analyses) for (r in a$results) for (v in r$values) {
    rows[[length(rows) + 1L]] <- data.frame(result_id = v$result_id, statistic = v$statistic,
                                            stato_label = v$stato_label, stato_iri = v$stato_iri,
                                            value = v$value_text)
  }
  do.call(rbind, rows)
}

test_that("the JSON document holds the rows of the long table, for every reader (S-14)", {
  skip_if_not_installed("xml2")
  skip_if_not_installed("rvest")
  # the document was built by code of its own, which gave other values and
  # other ids than stat_results_long() for the same tables
  same <- function(tables, file) {
    long <- stat_results_long(tables, paper_id = "p", source_file = file)
    doc <- stat_output_json(tables, paper_id = "p", source_file = file)
    expect_gt(nrow(long), 0)
    expect_equal(.json_values(doc), long[c("result_id", "statistic", "stato_label", "stato_iri", "value")],
                 ignore_attr = TRUE)
    expect_true(stat_output_validate(doc)$valid)
    # a row's id is the start of the ids of its values
    for (a in doc$analyses) for (r in a$results) {
      expect_true(all(startsWith(vapply(r$values, function(v) v$result_id, ""), paste0(r$result_id, "_"))))
    }
    invisible(doc)
  }

  expect_equal(same(read_stat_tables(test_path("fixtures", "formats", "sample.jasp")), "sample.jasp")$source_format,
               "JASP")
  expect_equal(same(read_stat_tables(test_path("fixtures", "formats", "sample.omv")), "sample.omv")$source_format,
               "jamovi")
  same(read_stat_tables(test_path("fixtures", "notebooks", "notebook_python.ipynb")), "notebook_python.ipynb")
  same(read_stat_tables(test_path("fixtures", "notebooks", "notebook_r.ipynb")), "notebook_r.ipynb")
  same(.ipynb_stat_line("TtestResult(statistic=4.89, pvalue=6.75e-05, df=22)"), "ttest.py")

  # R: printed output, and a value taken from the R object
  out <- c("> t.test(extra ~ group, data = sleep)", utils::capture.output(t.test(extra ~ group, data = sleep)),
           "> summary(lm(extra ~ group, data = sleep))",
           utils::capture.output(summary(lm(extra ~ group, data = sleep))))
  expect_equal(same(read_r_output(out, source_label = "a.R"), "a.R")$source_format, "R")
  rec <- .r_capture_value(t.test(extra ~ group, data = sleep), "t.test(extra ~ group, data = sleep)")
  rec$line <- 2L
  rec$call_text <- "t.test(extra ~ group, data = sleep)"
  same(.r_captures_to_tables(list(rec), source_label = "a.R"), "a.R")

  dir <- withr::local_tempdir()
  smcl <- file.path(dir, "x.smcl")
  writeLines(c(
    "{smcl}", "{com}. regress price mpg", "",
    "{txt}      Source {c |}       SS           df       MS      Number of obs   ={res}     1,234",
    "{txt}{hline 13}{c +}{hline 34}   F(1, 1232)      = {res}    20.26",
    "{txt}       Model {c |} {res} 139449474         1   139449474   {txt}Prob > F        ={res}    0.0000",
    "{txt}    Residual {c |} {res} 495615923        72  6883554.48   {txt}R-squared       ={res}    0.2196", ""), smcl)
  expect_equal(same(import_stata_smcl(smcl), "x.smcl")$source_format, "Stata")

  mplus <- file.path(dir, "m.out")
  writeLines(c("Mplus VERSION 8.8", "", "INPUT INSTRUCTIONS", "", "  MODEL: f BY y1 y2;", "", "MODEL RESULTS", "",
               "                                                    Two-Tailed",
               "                    Estimate       S.E.  Est./S.E.    P-Value", "",
               " F        BY",
               "    Y1                 0.900      0.100      9.000      0.000",
               "    Y2                 0.832      0.093      8.946      0.000", ""), mplus)
  expect_equal(same(import_mplus_output(mplus), "m.out")$source_format, "Mplus")

  # an .spv table: each value has the name and type of its "Statistics" cell;
  # the document gave all three the name "value" and no type
  spv <- list(list(analysis = "T-Test", title = "One-Sample Test", syntax = "T-TEST.", is_chart = FALSE,
                   table_index = 1L,
                   data = structure(data.frame(Statistics = c("t", "df", "Sig. (2-tailed)"), Variables = "score",
                                               value = c("2.31", "40", "0.026")),
                                    spv_row_dims = "Variables", spv_col_dims = "Statistics")),
              list(analysis = "Graph", title = "Scatter", is_chart = TRUE, table_index = 2L,
                   data = data.frame(x = c(1, 2), y = c(2, 3))))
  doc <- same(spv, "x.spv")
  expect_equal(doc$source_format, "SPSS")
  expect_length(doc$analyses, 1L)
  expect_equal(doc$analyses[[1]]$table_title, "One-Sample Test")
  v <- .json_values(doc)
  expect_equal(v$statistic, c("t", "df", "Sig. (2-tailed)"))
  expect_equal(v$stato_label, c("t-statistic", "number of degrees of freedom", "p-value"))
  expect_equal(doc$analyses[[1]]$results[[3]]$row_label, "score")
})

test_that("the JSON document keeps what the long table keeps, and no more (S-14)", {
  # two columns with the same header: the second replaced the first; and a
  # cell with two degrees of freedom was one text value
  tb <- list(list(analysis = "Anova", title = "Anova", line = 2L, line_seq = 1L, call_fn = "aov_car",
                  data = data.frame(Effect = c("a", "b"), df = c("2, 560", "1, 280"), F = c("3.1", "4.2"),
                                    F = c("1", "2"), check.names = FALSE)))
  doc <- stat_output_json(tb, "p", "a.R")
  long <- stat_results_long(tb, "p", "a.R")
  expect_equal(.json_values(doc), long[c("result_id", "statistic", "stato_label", "stato_iri", "value")],
               ignore_attr = TRUE)
  row1 <- doc$analyses[[1]]$results[[1]]
  expect_equal(row1$result_id, "a_r_l2_1_r1")
  expect_equal(row1$test_id, long$test_id[[1]])
  expect_equal(row1$row_label, "a")
  expect_named(row1$values, c("df_df1", "df_df2", "f_1", "f_2"))
  expect_equal(vapply(row1$values, function(v) v$statistic, ""), c("df1", "df2", "F", "F"), ignore_attr = TRUE)
  expect_equal(vapply(row1$values, function(v) v$value, 1), c(2, 560, 3.1, 1), ignore_attr = TRUE)
  expect_equal(row1$values$df_df2$stato_label, "denominator degrees of freedom")
  expect_equal(row1$values$df_df2$result_id, "a_r_l2_1_r1_df_df2")

  # a column of row numbers, a column without a header (V1) and a column with
  # a number as its header are no results; the document kept all three
  tb <- list(list(analysis = "a", title = NA, data = data.frame(grp = c("Human", "AI"), V1 = c("1", "2"),
                                                                 M = c("3.36", "4.08"))),
             list(analysis = "b", title = NA, data = data.frame(V1 = c("5", "7"), t = c("2.1", "3.3"),
                                                                 `0.61` = c("1", "2"), check.names = FALSE)))
  v <- .json_values(stat_output_json(tb))
  expect_equal(v$statistic, c("M", "M", "t", "t"))
  expect_equal(v$value, c("3.36", "4.08", "2.1", "3.3"))

  # a numbered listing of more than 20 data rows gives no document, as it
  # gives no rows in the long table; with a statistic column it gives both
  big <- data.frame(V1 = as.character(1:25), subjID = as.character(rep(1:5, 5)), gain = as.character(1:25 / 10))
  expect_null(stat_output_json(list(list(analysis = "d", title = NA, data = big))))
  big$t <- "2.1"
  doc <- stat_output_json(list(list(analysis = "d", title = NA, data = big)))
  expect_length(doc$analyses[[1]]$results, 25L)
  expect_named(doc$analyses[[1]]$results[[1]]$values, c("subjid", "gain", "t"))

  # the value is a number when the text is one; the text is kept beside it
  tb <- list(list(analysis = "x", title = "x", table_index = 1L,
                  data = data.frame(term = "a", t = "2.10", p = "< .001", BF10 = "Inf")))
  vals <- stat_output_json(tb, source_file = "x.omv")$analyses[[1]]$results[[1]]$values
  expect_identical(vals$t$value, 2.1)
  expect_identical(vals$t$value_text, "2.10")
  expect_identical(vals$p$value, "< .001")
  expect_identical(vals$bf10$value, "Inf")

  # nothing to hold: no document
  expect_null(stat_output_json(list()))
  expect_null(stat_output_json(list(list(analysis = "none", title = NA, data = NULL))))
})

test_that("one table holds the keys, identifiers, labels and families of statistic names (S-13)", {
  # the family was decided by patterns in .stat_family() alone, beside the
  # keys of the two maps; the table states it for each key
  v <- .STAT_VOCAB
  expect_named(v, c("key", "pattern", "tried_on", "id", "label", "family"))
  keys <- v[!is.na(v$key), ]
  patterns <- v[is.na(v$key), ]
  # a row is a key or a pattern, never both
  expect_true(all(is.na(keys$pattern)) && all(is.na(keys$tried_on)))
  expect_true(all(!is.na(patterns$pattern)) && all(is.na(patterns$id)))
  # a pattern without a family says that such a name has none (S-17)
  expect_equal(patterns$pattern[is.na(patterns$family)],
               c("^es\\[mann\\]$", "mcdonald", "(^|[^a-z])bic([^a-z]|$)|bayesian (information )?criterion",
                 "intraclass"))
  expect_setequal(unique(patterns$tried_on), c("as written", "without bracket"))

  # each key once, with an identifier that has a label
  expect_equal(nrow(keys), 344L)
  expect_equal(anyDuplicated(keys$key), 0L)
  expect_false(anyNA(keys$label))
  stato <- startsWith(keys$id, "STATO:")
  expect_true(all(keys$id[stato] %in% names(.STATO_LABELS)))
  expect_true(all(sub("^mcSTAT:", "", keys$id[!stato]) %in% names(.MC_STAT_LABELS)))
  # a key is found by exact comparison with a name in small letters, without
  # spaces around it and without a bracket at its end
  expect_identical(keys$key, .stato_strip_variant(gsub("[[:space:]]+", " ", tolower(trimws(keys$key)))))

  # the two maps are the keys of the table, in its order
  expect_identical(.STATO_MAP, stats::setNames(keys$id[stato], keys$key[stato]))
  expect_identical(.MC_STAT_MAP, stats::setNames(sub("^mcSTAT:", "", keys$id[!stato]), keys$key[!stato]))
  expect_length(.STATO_MAP, 275L)
  expect_length(.MC_STAT_MAP, 69L)

  # the families are the known ones; 121 keys have none
  known <- c("t", "F", "chisq", "z", "p", "df", "df1", "df2", "W", "Q", "d", "g", "meandiff", "median",
             "eta2", "omega2", "or", "rb", "bf", "r", "rho", "beta", "b", "se", "mean", "sd", "n", "alpha", "rsq",
             "ci_lower", "ci_upper", "ci")
  expect_true(all(v$family %in% c(known, NA)))
  expect_equal(sum(is.na(keys$family)), 121L)

  row <- function(k) unlist(keys[keys$key == k, c("id", "label", "family")], use.names = FALSE)
  expect_equal(row("t"), c("STATO:0000176", "t-statistic", "t"))
  expect_equal(row("sig. (2-tailed)"), c("STATO:0000700", "p-value", "p"))
  expect_equal(row("mean difference"), c("mcSTAT:meanDifference", "mean difference", "meandiff"))
  expect_equal(row("std. error mean"), c("STATO:0000037", "standard error of the mean", "se"))
  expect_equal(row("lower bound"), c("STATO:0000196", "confidence interval", "ci_lower"))
  expect_equal(row("df1"), c("STATO:0000498", "numerator degrees of freedom", "df1"))
  expect_equal(row("partial eta squared"), c("mcSTAT:partialEtaSquared", "partial eta-squared", "eta2"))
  expect_equal(row("ss"), c("mcSTAT:sumOfSquares", "sum of squares", NA))
})

test_that(".stat_family() takes its answer from the table of statistic names (S-13)", {
  # 1,793 names (the keys of the table, the headers and statistic names of the
  # readers' outputs, the names papers report, headers as SPSS, JASP, jamovi,
  # R, Stata and Mplus print them) with the family of each: the one it had
  # before the table was made, but for the names whose family was decided
  # anew (S-17). A family decides which reported statistics are compared with
  # which output values, so none may change without being meant: when one is
  # changed on purpose, change its line in the file too.
  ref <- utils::read.csv(test_path("fixtures", "formats", "stat_family_reference.csv"), encoding = "UTF-8",
                         na.strings = "", colClasses = "character")
  expect_equal(nrow(ref), 1793L)
  now <- .stat_family(ref$label)
  differs <- which(!((is.na(now) & is.na(ref$family)) | (!is.na(now) & !is.na(ref$family) & now == ref$family)))
  expect_equal(ref$label[differs], character(0))
  # one name at a time gives the same as all names in one call
  some <- seq(1, nrow(ref), by = 7)
  expect_identical(vapply(ref$label[some], .stat_family, "", USE.NAMES = FALSE), now[some])

  # a key's family is the one its row states
  keys <- .STAT_VOCAB[!is.na(.STAT_VOCAB$key), ]
  expect_identical(.stat_family(keys$key), keys$family)
  expect_identical(.stat_family(toupper(paste0("  ", keys$key, " "))), keys$family)

  # the name as written first, then the key, then the patterns
  expect_equal(.stat_family(c("stat[stud]", "stat[welc]", "stat[mann]", "stat[bf]", "stat")),
               c("t", "t", "W", NA, NA))
  expect_equal(.stat_family(c("p[hf]", "df[stud]", "es[stud]", "cil[stud]", "ciues[stud]")),
               c("p", "df", "d", "ci_lower", "ci_upper"))
  expect_equal(.stat_family(c("Cohen's d", "95% CI", "t-test", "Pr(>F)", "Std. Error Mean", "Mean  Difference",
                              "mean of the differences", "Sig. (2-tailed)", "df1", "Partial Eta Squared")),
               c("d", "ci", "t", "p", "se", "meandiff", "meandiff", "p", "df1", "eta2"))
  # what is no name of a statistic has no family
  expect_identical(.stat_family(c(NA, "", "condition", "V1")), rep(NA_character_, 4))
  expect_identical(.stat_family(NULL), NA_character_)
  expect_identical(.stat_family(character(0)), character(0))

  # the row of a key decides, also when it states no family: the patterns are
  # for names the table does not list
  v <- .STAT_VOCAB
  v$family[which(v$key == "p")] <- "df"
  v$family[which(v$key == "t value")] <- NA
  testthat::local_mocked_bindings(.STAT_VOCAB = v)
  expect_equal(.stat_family(c("p", "P", "p[hf]", "p-values")), c("df", "df", "df", "p"))
  expect_equal(.stat_family(c("t value", "t values")), c(NA, "t"))
})

test_that("the type of a header or an .spv label is read from the table of statistic names (S-13)", {
  # stato_type_column() and .spv_stato_type_label() looked a key up in two
  # maps and wrote the same list out five times
  expect_equal(.stat_key_id(c("t", "ss", "no such key", NA)),
               c("STATO:0000176", "mcSTAT:sumOfSquares", NA, NA))
  expect_equal(.stato_term("STATO:0000700"),
               list(annotationValue = "p-value", termSource = "STATO",
                    termAccession = "http://purl.obolibrary.org/obo/STATO_0000700"))
  expect_equal(.stato_term("mcSTAT:sumOfSquares"),
               list(annotationValue = "sum of squares", termSource = "metacheck",
                    termAccession = paste0(.MC_STAT_NS, "sumOfSquares")))

  # every key gets the type of its row, as a header and as an .spv label
  keys <- .STAT_VOCAB[!is.na(.STAT_VOCAB$key), ]
  for (f in list(stato_type_column, .spv_stato_type_label)) {
    typed <- lapply(keys$key, f)
    expect_equal(vapply(typed, function(x) x$annotationValue, ""), keys$label)
    expect_equal(vapply(typed, function(x) x$termSource, ""),
                 ifelse(startsWith(keys$id, "STATO:"), "STATO", "metacheck"))
  }
  # the cases with rules of their own
  expect_equal(stato_type_column("stat[stud]")$annotationValue, "t-statistic")
  expect_equal(stato_type_column("stat[mann]")$annotationValue, "Wilcoxon rank sum statistic")
  expect_equal(stato_type_column("p[hf]")$annotationValue, "p-value")
  expect_equal(stato_type_column("W", "shapiro.test")$annotationValue, "Shapiro-Wilk W statistic")
  expect_equal(stato_type_column("mean in group a")$annotationValue, "sample mean")
  expect_equal(stato_type_column("sample.size.2")$annotationValue, "study group population size")
  expect_equal(stato_type_column("Some Header"), list(annotationValue = "Some Header", termSource = "",
                                                      termAccession = ""))
  expect_equal(stato_type_column(NA), list(annotationValue = NA_character_, termSource = "", termAccession = ""))
  expect_equal(.spv_stato_type_label("Type III Sum of Squares")$annotationValue, "sum of squares")
  expect_equal(.spv_stato_type_label("t-test for Equality of Means / Sig. (2-tailed)")$annotationValue, "p-value")
  expect_equal(.spv_stato_type_label("Hypothesis Test / Wald Chi-Square")$annotationValue, "Wald statistic")
  expect_equal(.spv_stato_type_label("Error(group)")$termSource, "")
})

test_that("names that a wide pattern gave a wrong family have the right one (S-17a)", {
  fam <- function(...) .stat_family(c(...))
  # the part after the last "/" of an SPSS label says what the value is
  expect_equal(fam("t-test for Equality of Means / t", "t-test for Equality of Means / df",
                   "t-test for Equality of Means / Mean Difference",
                   "t-test for Equality of Means / Std. Error Difference",
                   "t-test for Equality... / Std. Error Diff...",
                   "Levene's Test for Equality of Variances / F"),
               c("t", "df", "meandiff", "se", "se", "F"))
  expect_equal(fam("Unstandardized Coefficients / B", "Unstandardized Coefficients / Std. Error",
                   "Standardized Coefficients / Beta"), c("b", "se", "beta"))
  expect_equal(fam("x / stat[mann]", "x / p[hf]"), c("W", "p"))
  # a last part without a family: the whole label, as before
  expect_equal(fam("Chi-Square Tests / Value", "Collinearity Statistics / Tolerance", "Men / n = 23 ( P)"),
               c("chisq", NA, NA))
  # a label that is a key keeps the family of its row
  expect_equal(fam("Hypothesis Test / Wald Chi-Square", "N / Missing"), c("chisq", NA))

  # "unstandardi" before "standardi", and a standard error before both
  expect_equal(fam("Unstandardized B", "Unstandardized", "Standardized B", "standardized estimate"),
               c("b", "b", "beta", "beta"))
  expect_equal(fam("Std. Error of the Estimate", "Standard Error of Estimate", "Coefficients Std. Error",
                   "Std. Error of Beta", "Estimate", "Std. Error Mean"),
               c("se", "se", "se", "se", "b", "se"))
  # "ci" is a word of its own, not two letters inside another word
  expect_equal(fam("Coefficient", "Coefficient of variation", "specificity", "precision"), c("b", NA, NA, NA))
  expect_equal(fam("95% CI", "CI95%", "95%CI", "CIs", "ci", "confidence interval"), rep("ci", 6))
  # not a Bayes factor, an odds ratio, omega-squared or Pearson's r
  expect_equal(fam("Bayesian IC", "Bayesian (BIC)", "Schwarz's Bayesian Criterion (BIC)", "BIC",
                   "posterior odds", "prior odds", "McDonald omega", "McDonald's omega",
                   "mcdonald omega if item deleted", "Intraclass Correlation"), rep(NA_character_, 10))
  expect_equal(fam("Bayes factor", "BF10", "odds ratio", "omega", "Pearson Correlation"),
               c("bf", "bf", "or", "omega2", "r"))
  expect_equal(fam("Squared Multiple Correlation"), "rsq")
  # the bounds of an interval, written with its level or its words
  expect_equal(fam("95% Confidence Interval of the Difference / Lower", "95% Confidence Interval for Mean / Lower Bound",
                   "Bootstrap / BCa 95% Confidence Interval / Lower", "95% CI Lower", "Lower 95% CI",
                   "95% Confidence Interval Lower", "CI_low", "Lower 2.5%"), rep("ci_lower", 8))
  expect_equal(fam("95% Confidence Interval of the Difference / Upper", "95% Confidence Interval for B / Upper Bound",
                   "95% CI Upper", "Upper 95% CI", "95% Confidence Interval Upper", "CI_high", "Upper 2.5%"),
               rep("ci_upper", 7))
  # no bound: the sphericity correction "Lower-bound" of SPSS, a quartile
  expect_equal(fam("Lower-bound", "lower quartile"), c("ci", "ci"))
  expect_equal(fam("Prob > chi2", "Chi Df", "chi2", "Chisq"), c("p", "df", "chisq", "chisq"))
  expect_equal(fam("SE Cohen's d", "95% CI for Cohen's d", "Cohen's d"), c("se", "ci", "d"))
  # the U of a Mann-Whitney test is the W that R prints: one family
  expect_equal(fam("U", "W", "Mann-Whitney U", "stat[mann]", "Wilcoxon W"), rep("W", 5))

  eq <- function(lhs, rhs, comp = rep("=", length(lhs)), df = NA)
    data.frame(text_id = 1, grp_id = 1, lhs = lhs, df = df, comp = comp, rhs = rhs, paper_id = "p")
  out <- function(stat, value) data.frame(source_file = "a.spv", analysis = "a1", statistic = stat, value = value)
  # a reported U is found in the output of R, SPSS and jamovi
  for (name in c("W", "Mann-Whitney U", "stat[mann]")) {
    m <- match_reported_output(eq(c("U", "p"), c("312.5", ".012")), out(c(name, "p"), c("312.5", "0.0123")))
    expect_true(m$found)
    expect_equal(m$n_matched, 2L)
  }
  # the t-test table of SPSS: the reported df and bounds are found in their
  # own cells, and a reported t does not match the df cell
  spss <- out(paste0("t-test for Equality of Means / ",
                     c("t", "df", "Mean Difference", "95% Confidence Interval of the Difference / Lower",
                       "95% Confidence Interval of the Difference / Upper")),
              c("2.312", "38", "1.254", "0.157", "2.351"))
  m <- match_reported_output(eq(c("t", "95% CI"), c("2.31", "[0.16, 2.35]"), df = c("(38)", NA)), spss)
  expect_true(m$found)
  expect_equal(m$n_matched, 4L)
  m <- match_reported_output(eq(c("t", "95% CI"), c("38.00", "[0.16, 2.35]")), spss, evidence = "any")
  expect_equal(m$n_matched, 2L)
  # the coefficients table of SPSS
  m <- match_reported_output(eq(c("b", "SE"), c("0.42", "0.11")),
                             out(c("Unstandardized Coefficients / B", "Unstandardized Coefficients / Std. Error",
                                   "Standardized Coefficients / Beta"), c("0.421", "0.113", "0.38")))
  expect_true(m$found)
  expect_equal(m$n_matched, 2L)
})

test_that("the spellings of a statistic that had no family have the one of the others (S-17b)", {
  fam <- function(...) .stat_family(c(...))
  expect_equal(fam("R Square", "R\u00b2", "R Square Change", "Adjusted R Square", "Adjusted R\u00b2", "Adj. R\u00b2",
                   "aR2", "Adj. R-squared", "R2"), rep("rsq", 9))
  expect_equal(fam("Standard Deviation", "std", "stdev", "Std. Deviation"), rep("sd", 4))
  expect_equal(fam("std err", "S.E.", "Std Error Mean", "std error difference", "sed", "stderr", "seSkew", "seKurt",
                   "stdse", "SErsq", "Std. err.", "Std.Err", "std.error"), rep("se", 13))
  expect_equal(fam("num", "nobs", "n_obs", "sample.size", "Valid", "No. Observations", "N / Valid", "length"),
               rep("n", 8))
  expect_equal(fam("meandiff", "est", "coef", "Coef.", "std.all", "Exp(B)", "partEta", "partialEta", "ges"),
               c("meandiff", "b", "b", "b", "beta", "or", "eta2", "eta2", "eta2"))
  # names that are no key of the table
  expect_equal(fam("g", "Hedges' g", "Cohens_d", "cohen-d", "Cohen d"), c("g", "g", "d", "d", "d"))
  expect_equal(fam("p.adj", "p adj", "p-val", "p-unc", "padj", "Exact Sig. (2-sided)", "Asymp. Sig. (2-tailed)",
                   "Sig. F Change", "Prob > F", "P>t", "P>|t|"), rep("p", 11))
  # as a formula is read, with spaces around its sign; not a posterior probability
  expect_equal(fam("Pr( > |t|)", "Pr( > F)", "p( > |t|)", "p(>|z|)", "P( > |\u03c72|)"), rep("p", 5))
  expect_equal(fam("P(>0)", "P(b > 0)"), c(NA_character_, NA_character_))
  expect_equal(fam("NumDF", "numDF", "DenDF", "denDF"), c("df1", "df1", "df2", "df2"))
  expect_equal(fam("lwr", "2.5 %", "asymp.LCL", "upr", "97.5 %", "asymp.UCL"),
               rep(c("ci_lower", "ci_upper"), each = 3))
  expect_equal(fam("[95% conf. interval]", "Est./S.E.", "x / Est./S.E."), c("ci", "z", "z"))
  # "p >" before another word is no p-value of Stata
  expect_equal(fam("p > 0", "p > threshold"), c(NA_character_, NA_character_))

  # the keys that had a family only through the label of their type state it
  keys <- .STAT_VOCAB[!is.na(.STAT_VOCAB$key), ]
  expect_true(all(!is.na(keys$family[keys$label %in% names(.stato_label_family)])))
  expect_equal(fam("Sig.", "Sig. (2-tailed)", "pholm", "num df", "denom df", "dof", "fstat", "t.ratio", "cor",
                   "Levene Statistic", "x2"),
               c("p", "p", "p", "df1", "df2", "df", "F", "t", "r", "F", "chisq"))
  expect_equal(fam("t-test for Equality of Means / Sig. (2-tailed)", "Levene's Test for Equality of Variances / Sig."),
               c("p", "p"))
  # so the header of a table in a paper is read as the same statistic
  cells <- .table_typed_cells(list(c("Variable", "B", "Std. Error", "Sig.", "R Square", "Exact Sig. (2-sided)"),
                                   c("age", "0.42", "0.11", ".003", ".21", ".04")), "Table 1")[[1]]
  expect_equal(vapply(cells, function(x) x$family, ""), c("b", "se", "p", "rsq", "p"))
  # a title "P-value" gives the type of the columns below it that have none
  expect_equal(.table_header_family(c("P-value / Linear", "p / Block 1 / Age", "Sig. / 1", "P values / T", "P-value / F",
                                      "Mean / Linear", "P-value of the slope / Age", "Group p / Age", "P-value", "Linear", "", NA)),
               c("p", "p", "p", "t", "F", NA, NA, NA, "p", NA, NA, NA))
  cells <- .table_typed_cells(list(c("Item", "Height / 1", "P-value / Cut", "P-value / Linear"),
                                   c("Dry matter", "249.3", "0.017", "<0.001")), "Table 3")[[1]]
  expect_equal(vapply(cells, function(x) x$family, ""), c("p", "p"))
  expect_equal(vapply(cells, function(x) x$value, 0), c(0.017, 0.001))

  eq <- function(lhs, rhs, comp = rep("=", length(lhs)), df = NA)
    data.frame(text_id = 1, grp_id = 1, lhs = lhs, df = df, comp = comp, rhs = rhs, paper_id = "p")
  out <- function(stat, value) data.frame(source_file = "a.txt", analysis = "a1", statistic = stat, value = value)
  matched <- function(e, o) match_reported_output(e, o)$n_matched
  # the p-value of the t-test table of SPSS
  expect_equal(matched(eq(c("t", "p"), c("2.31", ".026"), df = c("(38)", NA)),
                       out(paste0("t-test for Equality of Means / ", c("t", "df", "Sig. (2-tailed)")),
                           c("2.312", "38", "0.0263"))), 3L)
  # pingouin, SPSS, Stata with R's confint(), lmerTest
  expect_equal(matched(eq(c("g", "p"), c("0.41", ".026")), out(c("Hedges_g", "p-unc"), c("0.412", "0.0263"))), 2L)
  expect_equal(matched(eq(c("R2", "F"), c(".21", "5.32")),
                       out(c("R Square", "Adjusted R Square", "F"), c("0.212", "0.187", "5.321"))), 2L)
  expect_equal(matched(eq(c("b", "SE", "95% CI"), c("0.42", "0.11", "[0.20, 0.64]")),
                       out(c("Coef.", "Std. err.", "2.5 %", "97.5 %"), c("0.421", "0.113", "0.2", "0.642"))), 4L)
  expect_equal(matched(eq(c("F", "p"), c("5.32", ".012"), df = c("(2, 57)", NA)),
                       out(c("NumDF", "DenDF", "F value", "Pr(>F)"), c("2", "57", "5.321", "0.0121"))), 4L)
})

test_that("the type and the family of a name say the same (S-17c)", {
  fam <- function(...) .stat_family(c(...))
  type <- function(x, ...) stato_type_column(x, ...)$annotationValue
  # the estimate of a paired t-test is a mean difference in both
  expect_equal(fam("mean of the differences"), "meandiff")
  expect_equal(type("mean of the differences"), "mean difference")
  expect_equal(type("mean of x"), "sample mean")
  expect_equal(fam("Paired Differences / Mean", "Paired Differences / Std. Deviation",
                   "Paired Differences / Std. Error Mean"), c("meandiff", "sd", "se"))
  expect_equal(.spv_stato_type_label("Paired Differences / Mean")$annotationValue, "mean difference")
  expect_equal(.spv_stato_type_label("Paired Differences / Std. Deviation")$annotationValue,
               "standard deviation for sample")

  # a statistic with the variable it was computed on: typed, and with the
  # family of the statistic
  expect_equal(fam("mean (y)", "sd (y)", "length (y)", "median (rt)"), c("mean", "sd", "n", "median"))
  expect_equal(vapply(c("mean (y)", "sd (y)", "length (y)"), type, "", USE.NAMES = FALSE),
               c("sample mean", "standard deviation for sample", "study group population size"))
  # a key of that form is left whole
  expect_equal(fam("Prob (F-statistic)"), "p")
  expect_equal(type("Prob (F-statistic)"), "p-value")
  # two statistics in one cell are neither the one nor the other
  for (h in c("Mean (SD)", "M (SE)", "Median (IQR)", "n (%)", "Mean (95% CI)")) {
    expect_equal(stato_type_column(h), list(annotationValue = h, termSource = "", termAccession = ""))
  }
  expect_equal(fam("Mean (SD)", "M (SD)", "n (%)"), rep(NA_character_, 3))
  # lavaan's "Bayesian (BIC)" stays without a family
  expect_equal(fam("Bayesian (BIC)", "Akaike (AIC)"), c(NA_character_, NA_character_))
  expect_equal(.stat_strip_variable(c("mean (y)", "mean (sd)", "prob (f-statistic)", "mean", "mean of (x)", NA)),
               c("mean", "mean (sd)", "prob (f-statistic)", "mean", "mean of (x)", NA))

  # jamovi's effect size of a Mann-Whitney test is a rank-biserial correlation
  expect_equal(fam("es[mann]", "es[stud]", "es[welc]", "es"), c(NA, "d", "d", "d"))

  # the means and standard deviations of aggregate() are found
  d <- data.frame(g = rep(c("a", "b"), each = 4), y = c(1, 2, 3, 5, 4, 6, 8, 9),
                  z = c(10, 12, 11, 15, 20, 22, 25, 21))
  long <- do.call(rbind, lapply(c("mean", "sd"), function(f) {
    call <- sprintf("aggregate(cbind(y, z) ~ g, d, %s)", f)
    rec <- .r_capture_value(aggregate(cbind(y, z) ~ g, d, get(f)), call)
    rec$line <- 1L
    rec$call_text <- call
    stat_results_long(.r_captures_to_tables(list(rec), source_label = "a.R"), source_file = "a.R")
  }))
  expect_setequal(long$statistic, c("mean (y)", "mean (z)", "sd (y)", "sd (z)"))
  eq <- data.frame(text_id = 1, grp_id = 1, lhs = c("M", "SD"), df = NA, comp = "=", rhs = c("2.75", "1.71"),
                   paper_id = "p")
  m <- match_reported_output(eq, long)
  expect_true(m$found)
  expect_equal(m$n_matched, 2L)
})
