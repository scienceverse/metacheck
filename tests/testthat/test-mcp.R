test_that("metacheck_mcp_tools returns valid ellmer tool definitions", {
  skip_if_not_installed("ellmer")
  tools <- metacheck_mcp_tools()
  expect_true(is.list(tools))
  expect_equal(length(tools), 4L)
  names_vec <- vapply(tools, \(t) t@name, character(1))
  expect_true(all(c("metacheck_list_modules", "metacheck_module_help",
                    "metacheck_check_paper", "metacheck_check_text") %in% names_vec))
})

test_that("built-in R MCP JSON-RPC handler handles initialize, tools/list, and tools/call", {
  init <- .mcp_handle_request(list(jsonrpc = "2.0", id = 1L, method = "initialize", params = list()))
  expect_equal(init$result$serverInfo$name, "metacheck")
  expect_equal(init$result$protocolVersion, "2024-11-05")

  expect_null(.mcp_handle_request(list(jsonrpc = "2.0", method = "notifications/initialized")))

  listed <- .mcp_handle_request(list(jsonrpc = "2.0", id = 2L, method = "tools/list"))
  tool_names <- vapply(listed$result$tools, `[[`, character(1), "name")
  expect_equal(tool_names, c("metacheck_list_modules", "metacheck_module_help",
                             "metacheck_check_paper", "metacheck_check_text"))

  r_mods <- .mcp_handle_request(list(
    jsonrpc = "2.0", id = 3L, method = "tools/call",
    params = list(name = "list_modules", arguments = list())
  ))
  expect_false(r_mods$result$isError)
  mods_parsed <- jsonlite::fromJSON(r_mods$result$content[[1]]$text)
  expect_true(all(c("funding_check", "coi_check", "marginal", "repo_check") %in% mods_parsed$modules$name))

  r_txt <- .mcp_handle_request(list(
    jsonrpc = "2.0", id = 4L, method = "tools/call",
    params = list(
      name = "check_text",
      arguments = list(
        text = "The effect was marginally significant, p = .07.",
        modules = list("marginal")
      )
    )
  ))
  expect_false(r_txt$result$isError)
  txt_parsed <- jsonlite::fromJSON(r_txt$result$content[[1]]$text, simplifyVector = FALSE)
  expect_equal(txt_parsed$results[[1]]$traffic_light, "red")

  # End-to-end stdio loop over text connections
  in_file <- tempfile()
  out_file <- tempfile()
  on.exit(unlink(c(in_file, out_file)), add = TRUE)
  writeLines(c(
    '{"jsonrpc":"2.0","id":1,"method":"ping"}',
    '{"jsonrpc":"2.0","method":"notifications/initialized"}'
  ), in_file)
  con_in <- file(in_file, open = "r")
  con_out <- file(out_file, open = "w")
  on.exit({ try(close(con_in), silent = TRUE); try(close(con_out), silent = TRUE) }, add = TRUE)
  metacheck_mcp_server(use_mcptools = FALSE, input = con_in, output = con_out)
  close(con_out)
  lines <- readLines(out_file, warn = FALSE)
  expect_equal(length(lines), 1L)
  expect_equal(jsonlite::fromJSON(lines[1])$id, 1L)
})

test_that("both servers name the tools alike, and a name without metacheck_ is accepted", {
  skip_if_not_installed("ellmer")
  builtin <- vapply(.mcp_tool_defs(), `[[`, character(1), "name")
  ellmer_names <- vapply(metacheck_mcp_tools(), \(t) t@name, character(1))
  expect_equal(builtin, ellmer_names)
  builtin_desc <- vapply(.mcp_tool_defs(), `[[`, character(1), "description")
  expect_equal(builtin_desc, vapply(metacheck_mcp_tools(), \(t) t@description, character(1)))

  call <- function(name) .mcp_handle_request(list(
    jsonrpc = "2.0", id = 1L, method = "tools/call",
    params = list(name = name, arguments = list(module = "marginal"))))
  expect_false(call("metacheck_module_help")$result$isError)
  expect_false(call("module_help")$result$isError)
  bad <- call("metacheck_no_such_tool")
  expect_equal(bad$error$code, -32601L)
  expect_equal(bad$error$message, "Unknown tool: metacheck_no_such_tool")
})

test_that("check_paper gives an error for a file it cannot read, not an empty result", {
  # read() only warned and gave an empty paper, which the modules reported as
  # "There was no text to check" with traffic light "na", as if checked
  check <- function(path) .mcp_handle_request(list(
    jsonrpc = "2.0", id = 1L, method = "tools/call",
    params = list(name = "metacheck_check_paper",
                  arguments = list(path = path, modules = list("marginal")))))
  text_of <- function(r) r$result$content[[1]]$text

  r <- check(file.path(withr::local_tempdir(), "missing.docx"))
  expect_true(r$result$isError)
  expect_match(text_of(r), "There is no file at")

  pdf <- demofile("pdf")
  r <- check(pdf)
  expect_true(r$result$isError)
  expect_match(text_of(r), "Convert a PDF or a web page first with convert()", fixed = TRUE)

  r <- check(withr::local_tempdir())
  expect_true(r$result$isError)
  expect_match(text_of(r), "not of a folder")

  # a .json file that is not a paper
  notpaper <- withr::local_tempfile(fileext = ".json")
  writeLines('{"a": 1}', notpaper)
  r <- suppressWarnings(check(notpaper))
  expect_true(r$result$isError)
  expect_match(text_of(r), "Could not read")

  r <- check("")
  expect_true(r$result$isError)
  expect_match(text_of(r), "'path' is required")

  # a paper that can be read is checked
  r <- check(demofile("docx"))
  expect_false(r$result$isError)
  out <- jsonlite::fromJSON(text_of(r), simplifyVector = FALSE)
  expect_equal(out$results[[1]]$module, "marginal")
  expect_equal(out$results[[1]]$traffic_light, "yellow")
})

test_that("the mcptools server is started without mcptools' tools for R sessions", {
  skip_if_not_installed("mcptools")
  skip_if_not_installed("ellmer")
  seen <- NULL
  local_mocked_bindings(mcp_server = function(tools = NULL, ..., session_tools = TRUE) {
    seen <<- list(names = vapply(tools, \(t) t@name, character(1)), session_tools = session_tools)
    invisible(NULL)
  }, .package = "mcptools")
  metacheck_mcp_server()
  expect_false(seen$session_tools)
  expect_equal(seen$names, c("metacheck_list_modules", "metacheck_module_help",
                             "metacheck_check_paper", "metacheck_check_text"))
})
