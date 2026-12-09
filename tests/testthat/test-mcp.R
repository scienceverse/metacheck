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
  expect_true(all(c("list_modules", "module_help", "check_paper", "check_text") %in% tool_names))

  r_mods <- .mcp_handle_request(list(
    jsonrpc = "2.0", id = 3L, method = "tools/call",
    params = list(name = "list_modules", arguments = list())
  ))
  expect_false(r_mods$result$isError)
  mods_parsed <- jsonlite::fromJSON(r_mods$result$content[[1]]$text)
  expect_true(all(c("credit_check", "archival_check", "forensic_check", "prereg_dates") %in% mods_parsed$modules$name))

  r_txt <- .mcp_handle_request(list(
    jsonrpc = "2.0", id = 4L, method = "tools/call",
    params = list(
      name = "check_text",
      arguments = list(
        text = "Participants scored M = 3.45, SD = 1.10, N = 12.",
        modules = list("forensic_check")
      )
    )
  ))
  expect_false(r_txt$result$isError)
  txt_parsed <- jsonlite::fromJSON(r_txt$result$content[[1]]$text, simplifyVector = FALSE)
  expect_equal(txt_parsed$results[[1]]$traffic_light, "yellow")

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
