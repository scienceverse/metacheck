test_that("module_list", {
  expect_true(is.function(metacheck::module_list))
  expect_no_error(helplist <- help(module_list, metacheck))

  builtin <- module_list(external = FALSE)
  expect_true(is.data.frame(builtin))
  exp <- c("name", "title", "description", "section", "path", "source")
  expect_equal(names(builtin), exp)

  # print format
  op <- capture_output(print(builtin))
  expect_true(grepl("*** GENERAL ***", op, fixed = TRUE))

  # check all names and titles are unique
  expect_equal(builtin$name, unique(builtin$name))
  expect_equal(builtin$title, unique(builtin$title))
})

test_that("module_find", {
  expect_true(is.function(metacheck:::module_find))
  expect_no_error(helplist <- help(module_find, metacheck))

  expect_error(module_find())
  expect_error(module_find("notamodule"),
               "There were no modules that matched notamodule",
               fixed = TRUE )
  log <- lastlog()
  expect_equal(log$module, "notamodule")
  expect_equal(log$label, "module_find")

  # find built-in modules
  builtin <- module_list()
  path <- module_find(builtin$name[[1]])
  expect_true(file.exists(path))

  # find modules in wd or modules directory
  path <- module_find("no_error")
  expect_equal(path, "modules/no_error.R")

  path <- module_find("setup")
  expect_equal(path, "./setup.R")
})

test_that("module_info", {
  expect_true(is.function(metacheck::module_info))
  expect_no_error(helplist <- help(module_info, metacheck))

  expect_error(module_info("bad_arg"),
               "There were no modules that matched bad_arg")

  info <- module_info("marginal")
  expect_equal(info$title, "Marginal Significance")
  expect_equal(info$keywords, "results")
  expect_equal(info$author, "Daniel Lakens (\\email{D.Lakens@tue.nl})")
  expect_equal(info$description, "List all sentences that describe an effect as 'marginally significant'.")
  expect_equal(info$func_name, "marginal")

  mod_path <- test_path("modules", "no_error.R")
  info <- module_info(mod_path)
  expect_equal(info$title, "Demo No Error")
  expect_equal(info$description, "Demo description")
  expect_true(grepl("Demo details...", info$details, fixed = TRUE))
  expect_equal(info$author, list("Lisa DeBruine (\\email{debruine@gmail.com})", "Daniel Lakens"))
  expect_equal(info$func_name, "pvals2")
  expect_equal(info$param[[1]], list(name = "paper",
                                     description = "a paper object or paperlist object"))
  expect_equal(info$import, "dplyr")
})

test_that("module_help", {
  expect_true(is.function(metacheck::module_help))
  expect_no_error(helplist <- help(module_help, metacheck))

  expect_error(module_help("bad_arg"),
               "There were no modules that matched bad_arg")

  ml <- capture.output(module_list())
  mh <- capture.output(module_help())
  expect_equal(mh, ml)

  # marginal
  help <- module_help("marginal")

  title <- "Marginal Significance"
  usage <- "module_run(paper, \"marginal\", llm = llm_use())"
  desc <- "List all sentences that describe an effect as 'marginally significant'."
  def <- "- paper: a paper object or paperlist object  "

  output <- capture.output(help)
  expect_equal(output[[1]], title)
  expect_equal(output[[3]], desc)
  expect_equal(output[[5]], usage)
  expect_equal(output[[7]], def)

  expect_equal(class(help), "metacheck_module_help")
  expect_equal(help$title, title)
  expect_equal(help$description, desc)

  # TODO: test with argument
})

test_that("module_template", {
  expect_true(is.function(metacheck::module_template))
  expect_no_error(helplist <- help(module_template, metacheck))

  expect_error(module_template("a module", tempdir()),
               "The module_name must contain only letters, numbers, and _",
               fixed = TRUE)

  # there is no default folder (CRAN: no writing into the working directory)
  expect_error(module_template("demo"), "path")

  mod_dir <- withr::local_tempdir()
  module_template("demo", mod_dir)
  expect_true(file.exists(file.path(mod_dir, "demo.R")))

  # the module the template writes runs (#532): it used columns id and
  # section, which text_search() does not return
  expect_no_error(mo <- module_run(demopaper(), file.path(mod_dir, "demo.R")))
  expect_true("paper_id" %in% names(mo$summary_table))
  expect_equal(mo$traffic_light, "info")
})

test_that("printing a module's result without summary_text shows its title (C-9)", {
  # sprintf() with a NULL gave nothing to print
  dir <- withr::local_tempdir()
  mod <- file.path(dir, "no_summary.R")
  writeLines(c("#' No Summary", "#'", "#' @description", "#' Test.", "#'",
               "#' @param paper a paper", "#' @returns a list",
               "no_summary <- function(paper) list(traffic_light = \"green\")"), mod)
  mo <- module_run(test_paper(), mod)
  expect_null(mo$summary_text)
  expect_output(print(mo), "No Summary: ", fixed = TRUE)
})

test_that("module_run", {
  expect_true(is.function(metacheck::module_run))
  expect_no_error(helplist <- help(module_run, metacheck))

  paper <- demopaper()

  # errors
  expect_error( module_run() )
  expect_error( module_run(paper) )
  expect_error( module_run(paper, "notamodule"),
                "There were no modules that matched notamodule")

  module <- test_path("modules", "module-error.R")
  expect_error(module_run(paper, module),
               "The module .* code has errors")
  log <- lastlog()
  expect_equal(log$label, "module-error")
  expect_match(log$error, "unexpected")

  module <- test_path("modules", "code-error.R")
  expect_error(module_run(paper, module),
               "Running the module .* produced errors")
  log <- lastlog()
  expect_equal(log$label, "code-error")
  expect_equal("argument 1 is empty", log$error)

  module <- test_path("modules", "missing-pkg.R")
  expect_error(module_run(paper, module),
               "notarealpkg")

  module <- test_path("modules", "missing-importFrom.R")
  expect_error(module_run(paper, module),
               "dplyr::notarealfunction")

  # demo
  module <- test_path("modules", "no_error.R")
  mod_output <- module_run(paper, module)
  expected_summary <- data.frame(paper_id = paper$paper_id, p_values = 3)

  expect_equal(mod_output$module, module)
  expect_equal(mod_output$title, "Demo No Error")
  expect_equal(mod_output$traffic_light, "info")
  expect_equal(mod_output$section, "results")
  expect_equal(mod_output$report, "This is the report text.")
  expect_equal(mod_output$summary_text, "summary text")
  expect_equal(mod_output$paper, paper)
  expect_equal(mod_output$summary_table, expected_summary)

  first_char <- substr(mod_output$table$text, 1, 1)
  expect_true(all(first_char == "p"))

  # with argument
  mod_output <- module_run(paper, module,
                           demo_arg = "demo")
  expect_equal(mod_output$summary_text, "summary textdemo")
})

test_that("module_run: a name at the top of a module's file does not replace module_run()'s own (C-6)", {
  # the file was read into module_run()'s own frame, so a top-level `info`
  # or `paper` gave a result without title, section or paper, and no message
  dir <- withr::local_tempdir()
  mod <- file.path(dir, "collide.R")
  writeLines(c("#' Collide", "#'", "#' @description", "#' Test.", "#'",
               "#' @keywords results", "#'",
               "#' @param paper a paper", "#' @returns a list",
               "collide <- function(paper) list(summary_text = helper(paper))",
               "helper <- function(paper) paper$paper_id",
               "info <- list(note = \"a table of the module\")",
               "results <- 1",
               "paper <- NULL",
               "summary_table <- NULL"), mod)
  paper <- demopaper()
  out <- module_run(paper, mod)
  expect_equal(out$title, "Collide")
  expect_equal(out$section, "results")
  expect_equal(out$paper, paper)
  expect_equal(out$summary_text, paper$paper_id)
  expect_equal(out$summary_table, data.frame(paper_id = paper$paper_id))
})

test_that("module_run: @importFrom with several functions or on several lines (C-5)", {
  # two functions on one line: the second "was not there"; two lines:
  # module_run() stopped with "the condition has length > 1"
  module_lines <- function(func, import, body) {
    c("#' Imports", "#'", "#' @description", "#' Test.", "#'", import,
      "#'", "#' @param paper a paper", "#' @returns a list",
      paste0(func, " <- function(paper) { ", body, " }"))
  }
  dir <- withr::local_tempdir()
  paper <- test_paper()

  mod <- file.path(dir, "one_line.R")
  writeLines(module_lines(
    "one_line", "#' @importFrom tools file_ext file_path_sans_ext",
    "list(summary_text = paste(file_ext('a.txt'), file_path_sans_ext('a.txt')))"
  ), mod)
  expect_equal(module_info(mod)$importFrom,
               list(c("tools", "file_ext", "file_path_sans_ext")))
  expect_equal(module_run(paper, mod)$summary_text, "txt a")

  mod <- file.path(dir, "two_lines.R")
  writeLines(module_lines(
    "two_lines",
    c("#' @importFrom tools file_ext file_path_sans_ext", "#' @importFrom stats sd"),
    "list(summary_text = paste(file_ext('a.txt'), file_path_sans_ext('a.txt'), sd(1:3)))"
  ), mod)
  expect_equal(module_info(mod)$importFrom,
               list(c("tools", "file_ext", "file_path_sans_ext"), c("stats", "sd")))
  expect_equal(module_run(paper, mod)$summary_text, "txt a 1")
})

test_that("chaining modules - one paper", {
  paper <- demopaper()

  # chained run
  a <- module_run(paper, "all_p_values")
  b <- module_run(a, "chained")
  expect_equal(b$table, a$table[1:2, 1:2])

  # run without chaining
  c <- module_run(paper, "chained")
  expect_equal(c$table, data.frame(a = "not from prev"))
})

test_that("chaining modules - paperlist", {
  skip_no_psychsci()
  paper <- psychsci[1:5]

  p <- module_run(paper, "all_p_values")
  url <- module_run(paper, "all_urls")
  noerrors <- test_path("modules", "no_error.R")

  x <- paper |>
    module_run("all_p_values") |>
    module_run("all_urls") |>
    module_run(noerrors)

  expect_equal(names(x$summary_table), c("paper_id", "p_values", "urls", "p_values.no_error"))
  expect_equal(x$summary_table$p_values, p$summary_table$p_values)
  expect_equal(x$summary_table$urls, url$summary_table$urls)
})



test_that("get_prev_outputs", {
  expect_true(is.function(metacheck::get_prev_outputs))
  expect_no_error(helplist <- help(get_prev_outputs, metacheck))

  .__mc__prev_outputs <- list(mod_1 = list(a = 1, b = 2))
  f <- function(module, item) { get_prev_outputs(module, item, 1) }
  expect_equal(f("mod_1", "a"), 1)
  expect_null(f("mod_2", "a"))
})

test_that("all builtin modules have essential components", {
  modules <- module_list(external = FALSE)$name
  section_levels <- c("general", "intro", "method", "results", "discussion", "reference")

  # expect some content in roxygen header
  for (module in modules) {
    info <- module_info(module)
    expect_true(nzchar(info$title))
    expect_true(nzchar(info$description))
    expect_true(nzchar(info$details))

    expect_in(info$keywords[[1]], section_levels)
  }
})

test_that("all_urls", {
  paper <- demopaper()
  module <- "all_urls"
  urls <- module_run(paper, module)
  expect_equal(urls$traffic_light, "info")
  expect_contains(urls$table$text, "https://osf.io/48ncu")
  expect_equal(urls$module, module)

  # the report has their number and the list
  n <- nrow(urls$table)
  expect_equal(urls$summary_text, sprintf("We found %d possible URLs.", n))
  expect_match(module_report(urls), "https://osf.io/48ncu", fixed = TRUE)
  none <- module_run(test_paper("No address here."), module)
  expect_equal(none$summary_text, "We found no URLs.")
  expect_equal(none$traffic_light, "na")

  # names with a dot that are no address are left out
  names_only <- test_paper(c("We ran pwr.t.test in version 1.9.12.31 on data.csv.", "See osf.io/48ncu."))
  expect_equal(module_run(names_only, module)$table$text, "osf.io/48ncu")

  # iteration
  skip_no_psychsci()
  paper <- psychsci[1:5]
  mod_output <- module_run(paper, module)
  ids <- mod_output$table$paper_id |> unique()
  expect_contains(names(paper), ids)
})

test_that("every module runs on an empty paper or paper list and reports na (U79)", {
  # an empty paper list stopped nearly every module (paper_table() returned
  # no columns, text_search() logical ones), and an empty paper stopped the
  # repository modules, ethics_check, power and prereg_check
  skip_if_quick()
  llm_use(FALSE)
  for (m in module_list()$name) {
    for (input in list(paper(), paperlist(), list())) {
      light <- tryCatch(
        suppressWarnings(suppressMessages(module_run(input, m)))$traffic_light,
        error = function(e) paste("error:", conditionMessage(e)))
      # nothing to check is "na", not red ("no statement found") or green
      expect_equal(light, "na", label = m)
    }
  }
})

test_that("paper = NULL checks only a local folder (U78)", {
  # documented as allowed, but paper_id(NULL) stopped repo_check and every
  # module that runs it; the unknown id also became "0" through na_replace
  skip_if_quick()
  llm_use(FALSE)
  d <- withr::local_tempdir()
  write.csv(data.frame(id = 1:3, score = c(4, 5, 6)), file.path(d, "data.csv"),
            row.names = FALSE)
  writeLines(c("# analysis", "d <- read.csv(\"data.csv\")"), file.path(d, "analysis.R"))
  for (m in c("repo_check", "code_check", "data_check")) {
    mo <- suppressWarnings(suppressMessages(module_run(NULL, m, local_path = d)))
    expect_equal(nrow(mo$summary_table), 1, label = m)
    expect_true(is.na(mo$summary_table$paper_id), label = m)
  }
  mo <- suppressWarnings(suppressMessages(module_run(NULL, "repo_check", local_path = d)))
  expect_setequal(mo$table$file_name, c("analysis.R", "data.csv"))
})

test_that("a module's na_replace fills only its own summary columns in a chain (U77)", {
  # stat_check's na_replace = 0 turned open_practices' list cells into 0
  p1 <- test_paper("All data are at https://osf.io/abcde."); p1$paper_id <- "a"
  p2 <- test_paper("Nothing here, t(20) = 2.1, p = .04."); p2$paper_id <- "b"
  mo <- module_run(paperlist(p1, p2), "open_practices") |> module_run("stat_check")
  expect_true(all(vapply(mo$summary_table$code_statements, is.character, logical(1))))
})

test_that("marginal cites its reference with readable authors (U3)", {
  # the authors as one string were re-parsed into "Hartgerink &amp;, J. CH"
  r <- paste(unlist(module_run(demopaper(), "marginal")$report), collapse = "\n")
  expect_match(r, "Olsson-Collentine A, van Assen MALM, Hartgerink CHJ (2019)", fixed = TRUE)
})

test_that("module_info gives the same texts when roxygen2's markdown setting is on", {
  # devtools::document() switches it on for the rest of the session; the
  # description and details then came with an empty name
  ns <- asNamespace("roxygen2")
  skip_if_not(exists("roxy_meta_set", ns) && exists("roxy_meta_get", ns))
  cache <- metacheck:::.module_info_cache
  forget <- function() rm(list = ls(cache), envir = cache)
  old <- ns$roxy_meta_get("markdown")
  withr::defer({ ns$roxy_meta_set("markdown", old); forget() })
  forget()
  ns$roxy_meta_set("markdown", FALSE)
  off <- module_info("marginal")
  forget()
  ns$roxy_meta_set("markdown", TRUE)
  on <- module_info("marginal")
  expect_null(names(on$description))
  expect_null(names(on$details))
  expect_equal(on$description, off$description)
})

# a module's own `llm` argument (#894) ----

# a module that reports its `llm` value and the setting llm_use() has while
# it runs
.llm_module <- function(dir, name, args = "paper, llm = llm_use()",
                        body = "list(summary_text = paste(llm, llm_use()))") {
  mod <- file.path(dir, paste0(name, ".R"))
  writeLines(c(paste0("#' ", name), "#'", "#' @description", "#' Test.", "#'",
               "#' @param paper a paper", "#' @returns a list",
               paste0(name, " <- function(", args, ") { ", body, " }")), mod)
  normalizePath(mod, winslash = "/")
}

test_that("every builtin module has the llm argument, which copies llm_use() (#894)", {
  for (module in module_list()$name) {
    exprs <- parse(module_find(module))
    def <- Filter(\(e) is.call(e) && identical(e[[1]], as.name("<-")) &&
                    identical(e[[2]], as.name(module)), exprs)
    expect_equal(length(def), 1, info = module)
    expect_equal(formals(eval(def[[1]][[3]]))$llm, quote(llm_use()), info = module)
    expect_true("llm" %in% sapply(module_info(module)$param, \(p) p$name), info = module)
  }
})

test_that("module_run: a module's llm value holds only while it runs (#894)", {
  withr::local_options(metacheck.llm.use = FALSE)
  dir <- withr::local_tempdir()
  paper <- test_paper()
  mod <- .llm_module(dir, "says")

  expect_error(module_run(paper, mod, llm = bad_arg))
  expect_error(module_run(paper, mod, llm = "yes"), "`llm` must be TRUE or FALSE")
  expect_error(module_run(paper, mod, llm = NA), "`llm` must be TRUE or FALSE")

  # without the argument the module copies the global setting, as before
  out <- module_run(paper, mod)
  expect_equal(out$summary_text, "FALSE FALSE")
  expect_false(out$llm)
  llm_use(TRUE)
  out <- module_run(paper, mod)
  expect_equal(out$summary_text, "TRUE TRUE")
  expect_true(out$llm)

  # its own value, and the global setting is as it was afterwards
  out <- module_run(paper, mod, llm = FALSE)
  expect_equal(out$summary_text, "FALSE FALSE")
  expect_false(out$llm)
  expect_true(llm_use())
  llm_use(FALSE)
  out <- module_run(paper, mod, llm = TRUE)
  expect_equal(out$summary_text, "TRUE TRUE")
  expect_true(out$llm)
  expect_false(llm_use())

  # also after an error in the module
  fails <- .llm_module(dir, "fails", body = "stop('no')")
  expect_error(module_run(paper, fails, llm = TRUE), "no")
  expect_false(llm_use())
})

test_that("module_run: a module without the llm argument still runs, and follows the value (#894)", {
  withr::local_options(metacheck.llm.use = FALSE)
  dir <- withr::local_tempdir()
  paper <- test_paper()
  old <- .llm_module(dir, "old", args = "paper",
                     body = "list(summary_text = as.character(llm_use()))")
  expect_equal(module_run(paper, old)$summary_text, "FALSE")
  expect_equal(module_run(paper, old, llm = TRUE)$summary_text, "TRUE")
  expect_false(llm_use())

  # it still reads the results of the modules before it in a chain
  first <- .llm_module(dir, "first")
  reads <- .llm_module(dir, "reads", args = "paper", body = sprintf(
    "list(summary_text = get_prev_outputs('%s', 'summary_text'))", first))
  out <- module_run(paper, first) |> module_run(reads, llm = TRUE)
  expect_equal(out$summary_text, "FALSE FALSE")
})

test_that("a series of modules: each module has its own llm value (#894)", {
  withr::local_options(metacheck.llm.use = FALSE)
  dir <- withr::local_tempdir()
  paper <- test_paper()
  a <- .llm_module(dir, "mod_a")
  b <- .llm_module(dir, "mod_b")
  # reads the result made earlier in the series, and does not run mod_a again
  c <- .llm_module(dir, "mod_c", body = sprintf(
    "list(summary_text = paste(llm, get_prev_outputs('%s', 'summary_text')))", a))

  args <- list(list(llm = TRUE), list(llm = TRUE))
  names(args) <- c(b, c)
  out <- report_module_run(paper, c(a, b, c), args = args)
  expect_equal(out[[a]]$summary_text, "FALSE FALSE")
  expect_equal(out[[b]]$summary_text, "TRUE TRUE")
  expect_equal(out[[c]]$summary_text, "TRUE FALSE FALSE")
  expect_equal(unname(sapply(out[c(a, b, c)], \(mo) mo$llm)), c(FALSE, TRUE, TRUE))
  expect_false(llm_use())

  # the same with the pipe, and with the global setting on
  llm_use(TRUE)
  out <- module_run(paper, a, llm = FALSE) |> module_run(b) |> module_run(c, llm = FALSE)
  expect_equal(out$summary_text, "FALSE FALSE FALSE")
  expect_equal(out$prev_outputs[[b]]$summary_text, "TRUE TRUE")
  expect_true(llm_use())
})

test_that("a module that starts another module hands its llm value on (#894)", {
  withr::local_options(metacheck.llm.use = FALSE)
  dir <- withr::local_tempdir()
  paper <- test_paper()
  inner <- .llm_module(dir, "inner")
  # hands the value on by name, as the builtin modules do
  outer <- .llm_module(dir, "outer", body = sprintf(
    "list(summary_text = module_run(paper, '%s', llm = llm)$summary_text)", inner))
  # an inner module started without it copies the value in force
  plain <- .llm_module(dir, "plain", body = sprintf(
    "list(summary_text = module_run(paper, '%s')$summary_text)", inner))
  # an inner module given the opposite value, and the outer one's after it
  mixed <- .llm_module(dir, "mixed", body = sprintf(
    "list(summary_text = paste(module_run(paper, '%s', llm = !llm)$summary_text, llm_use()))", inner))

  expect_equal(module_run(paper, outer, llm = TRUE)$summary_text, "TRUE TRUE")
  expect_equal(module_run(paper, plain, llm = TRUE)$summary_text, "TRUE TRUE")
  expect_equal(module_run(paper, mixed, llm = TRUE)$summary_text, "FALSE FALSE TRUE")
  llm_use(TRUE)
  expect_equal(module_run(paper, outer, llm = FALSE)$summary_text, "FALSE FALSE")
  expect_equal(module_run(paper, plain, llm = FALSE)$summary_text, "FALSE FALSE")
  expect_equal(module_run(paper, mixed, llm = FALSE)$summary_text, "TRUE TRUE FALSE")
  expect_true(llm_use())
})

test_that("the run's memory of a module's result keeps llm = TRUE and FALSE apart (#894)", {
  withr::local_options(metacheck.llm.use = FALSE)
  f <- function(paper, llm = llm_use()) NULL
  expect_false(.session_module_args(f, list())$llm)
  expect_true(.session_module_args(f, list(llm = TRUE))$llm)
  expect_false(identical(.session_module_args(f, list()),
                         .session_module_args(f, list(llm = TRUE))))
})
