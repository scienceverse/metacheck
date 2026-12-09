#' Model Context Protocol (MCP) tools and server for metacheck
#'
#' @description
#' Expose metacheck checks as Model Context Protocol (MCP) tools so AI
#' assistants, coding agents, and external editorial workflows can call
#' metacheck directly (#571).
#'
#' @details
#' - `metacheck_mcp_tools()` returns a list of `ellmer::tool()` definitions
#'   wrapping `module_list()`, `module_help()`, and `module_run()` on files or
#'   raw text. These can be passed directly into
#'   `mcptools::mcp_server(tools = metacheck_mcp_tools())` or registered with an
#'   `ellmer` chat session.
#' - `metacheck_mcp_server()` starts an MCP server over stdio. When the
#'   optional `mcptools` package is installed (and `use_mcptools = TRUE`), it
#'   delegates to `mcptools::mcp_server(tools = metacheck_mcp_tools())`;
#'   otherwise it runs a built-in JSON-RPC 2.0 MCP stdio server using
#'   `jsonlite`.
#'
#' @name metacheck_mcp
#' @aliases metacheck_mcp_tools metacheck_mcp_server
NULL

.mcp_protocol_version <- "2024-11-05"

.mcp_df_to_list <- function(df, max_rows = 50L) {
  if (!is.data.frame(df)) return(NULL)
  n <- nrow(df)
  sub <- if (n > max_rows) utils::head(df, max_rows) else df
  list(rows = sub, n_rows = as.integer(n), truncated = n > max_rows)
}

.mcp_format_output <- function(out, mod_name = NULL) {
  list(
    module = out$module %||% mod_name,
    title = out$title %||% NULL,
    traffic_light = out$traffic_light %||% NULL,
    summary_text = out$summary_text %||% NULL,
    summary_table = if (is.data.frame(out$summary_table)) .mcp_df_to_list(out$summary_table) else NULL,
    table = if (is.data.frame(out$table)) .mcp_df_to_list(out$table) else NULL
  )
}

.mcp_tool_defs <- function() {
  list(
    list(
      name = "list_modules",
      description = "List available metacheck modules with titles and keywords.",
      inputSchema = list(
        type = "object",
        properties = stats::setNames(list(), character(0)),
        additionalProperties = FALSE
      )
    ),
    list(
      name = "module_help",
      description = "Return title, description, and parameters for a metacheck module.",
      inputSchema = list(
        type = "object",
        properties = list(
          module = list(type = "string", description = "Module name (e.g. 'credit_check').")
        ),
        required = list("module"),
        additionalProperties = FALSE
      )
    ),
    list(
      name = "check_paper",
      description = "Run one or more metacheck modules on a local paper file (PDF, XML, JSON, HTML).",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(type = "string", description = "Path to the manuscript file."),
          modules = list(
            type = "array",
            items = list(type = "string"),
            description = "Module names to run in order."
          )
        ),
        required = list("path", "modules"),
        additionalProperties = FALSE
      )
    ),
    list(
      name = "check_text",
      description = "Run one or more metacheck modules directly on raw manuscript text.",
      inputSchema = list(
        type = "object",
        properties = list(
          text = list(type = "string", description = "Manuscript text or excerpt."),
          modules = list(
            type = "array",
            items = list(type = "string"),
            description = "Module names to run in order."
          ),
          title = list(type = "string", description = "Optional paper title.")
        ),
        required = list("text", "modules"),
        additionalProperties = FALSE
      )
    )
  )
}

.mcp_run_tool <- function(name, args = list()) {
  if (identical(name, "list_modules")) {
    mods_df <- module_list()
    cols <- intersect(c("name", "title", "description", "section"), names(mods_df))
    sub <- mods_df[, cols, drop = FALSE]
    return(list(modules = sub, count = nrow(sub)))
  }

  if (identical(name, "module_help")) {
    m <- as.character(args$module %||% "")
    if (!nzchar(trimws(m))) stop("'module' is required")
    info <- module_info(m)
    return(list(
      name = m,
      title = info$title %||% m,
      description = info$description %||% "",
      details = info$details %||% "",
      keywords = info$keywords %||% character(0)
    ))
  }

  if (identical(name, "check_paper")) {
    path <- as.character(args$path %||% "")
    mods <- as.character(unlist(args$modules %||% character(0)))
    if (!nzchar(trimws(path))) stop("'path' is required")
    if (!length(mods)) stop("'modules' must be a non-empty character vector")
    paper <- read(path)
    cur <- paper
    res <- list()
    for (m in mods) {
      cur <- module_run(cur, m)
      res[[length(res) + 1L]] <- .mcp_format_output(cur, m)
    }
    return(list(path = path, results = res))
  }

  if (identical(name, "check_text")) {
    txt <- as.character(args$text %||% "")
    mods <- as.character(unlist(args$modules %||% character(0)))
    title <- as.character(args$title %||% "Draft Manuscript")
    if (!length(mods)) stop("'modules' must be a non-empty character vector")
    paper <- test_paper(text = txt)
    if (nzchar(trimws(title)) && is.data.frame(paper$info) && nrow(paper$info)) {
      paper$info$title[1] <- title
    }
    cur <- paper
    res <- list()
    for (m in mods) {
      cur <- module_run(cur, m)
      res[[length(res) + 1L]] <- .mcp_format_output(cur, m)
    }
    return(list(results = res))
  }

  stop(sprintf("Unknown tool: %s", name))
}

# Handle one decoded JSON-RPC 2.0 message; returns a list response or NULL for notifications
.mcp_handle_request <- function(msg) {
  msg_id <- msg$id
  method <- as.character(msg$method %||% "")
  params <- msg$params %||% list()

  if (startsWith(method, "notifications/")) return(NULL)

  if (identical(method, "initialize")) {
    ver <- tryCatch(as.character(utils::packageVersion("metacheck")), error = \(e) "0.0.0")
    return(list(
      jsonrpc = "2.0",
      id = msg_id,
      result = list(
        protocolVersion = .mcp_protocol_version,
        capabilities = list(tools = list(listChanged = FALSE)),
        serverInfo = list(name = "metacheck", version = ver)
      )
    ))
  }

  if (identical(method, "ping")) {
    return(list(jsonrpc = "2.0", id = msg_id, result = stats::setNames(list(), character(0))))
  }

  if (identical(method, "tools/list")) {
    return(list(jsonrpc = "2.0", id = msg_id, result = list(tools = .mcp_tool_defs())))
  }

  if (identical(method, "tools/call")) {
    tname <- params$name
    targs <- params$arguments %||% list()
    if (!is.character(tname) || length(tname) != 1L) {
      return(list(
        jsonrpc = "2.0", id = msg_id,
        error = list(code = -32602L, message = "Invalid tools/call params")
      ))
    }
    out <- tryCatch({
      payload <- .mcp_run_tool(tname, targs)
      txt <- jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null", na = "null", pretty = TRUE)
      list(
        jsonrpc = "2.0", id = msg_id,
        result = list(
          content = list(list(type = "text", text = as.character(txt))),
          isError = FALSE
        )
      )
    }, error = function(e) {
      if (grepl("^Unknown tool:", conditionMessage(e))) {
        list(jsonrpc = "2.0", id = msg_id, error = list(code = -32601L, message = conditionMessage(e)))
      } else {
        list(
          jsonrpc = "2.0", id = msg_id,
          result = list(
            content = list(list(type = "text", text = paste("Error:", conditionMessage(e)))),
            isError = TRUE
          )
        )
      }
    })
    return(out)
  }

  list(
    jsonrpc = "2.0", id = msg_id,
    error = list(code = -32601L, message = sprintf("Method not found: %s", method))
  )
}

#' Return `ellmer::tool()` objects wrapping metacheck checks for MCP / LLM use
#'
#' @returns a list of `ellmer` tool objects suitable for
#'   `mcptools::mcp_server(tools = metacheck_mcp_tools())` or `ellmer` chats.
#' @export
metacheck_mcp_tools <- function() {
  if (!requireNamespace("ellmer", quietly = TRUE)) {
    stop("Package 'ellmer' is required for metacheck_mcp_tools().", call. = FALSE)
  }
  to_json <- function(x) {
    as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", pretty = TRUE))
  }

  list(
    ellmer::tool(
      fun = function() to_json(.mcp_run_tool("list_modules")),
      name = "metacheck_list_modules",
      description = "List available metacheck check modules with titles and descriptions.",
      arguments = list()
    ),
    ellmer::tool(
      fun = function(module) to_json(.mcp_run_tool("module_help", list(module = module))),
      name = "metacheck_module_help",
      description = "Return documentation and metadata for a metacheck module.",
      arguments = list(
        module = ellmer::type_string("Module name (e.g. 'credit_check').")
      )
    ),
    ellmer::tool(
      fun = function(path, modules) {
        to_json(.mcp_run_tool("check_paper", list(path = path, modules = modules)))
      },
      name = "metacheck_check_paper",
      description = "Run one or more metacheck modules on a local manuscript file (PDF, XML, JSON, HTML).",
      arguments = list(
        path = ellmer::type_string("Path to the manuscript file."),
        modules = ellmer::type_array(ellmer::type_string(), "Module names to run in order.")
      )
    ),
    ellmer::tool(
      fun = function(text, modules, title = "Draft Manuscript") {
        to_json(.mcp_run_tool("check_text", list(text = text, modules = modules, title = title)))
      },
      name = "metacheck_check_text",
      description = "Run one or more metacheck modules directly on raw manuscript text.",
      arguments = list(
        text = ellmer::type_string("Manuscript text or excerpt to check."),
        modules = ellmer::type_array(ellmer::type_string(), "Module names to run in order."),
        title = ellmer::type_string("Optional manuscript title.", required = FALSE)
      )
    )
  )
}

#' Start a metacheck Model Context Protocol (MCP) server over stdio
#'
#' @param use_mcptools logical; if `TRUE` (default) and the `mcptools` package
#'   is installed, delegates to `mcptools::mcp_server(tools = metacheck_mcp_tools())`.
#'   Otherwise runs metacheck's built-in stdio JSON-RPC 2.0 MCP loop.
#' @param input optional connection to read JSON-RPC lines from (defaults to
#'   `file("stdin")`).
#' @param output optional connection to write JSON-RPC responses to (defaults
#'   to `stdout()`).
#'
#' @returns invisibly returns `0L`.
#' @export
metacheck_mcp_server <- function(use_mcptools = TRUE, input = NULL, output = NULL) {
  if (isTRUE(use_mcptools) && is.null(input) && is.null(output) &&
      requireNamespace("mcptools", quietly = TRUE)) {
    mcp_srv <- getExportedValue("mcptools", "mcp_server")
    return(mcp_srv(tools = metacheck_mcp_tools()))
  }

  con_in <- if (is.null(input)) file("stdin", open = "r") else input
  on.exit(if (is.null(input)) close(con_in), add = TRUE)

  emit <- function(obj) {
    line <- paste0(jsonlite::toJSON(obj, auto_unbox = TRUE, null = "null", na = "null"), "\n")
    if (is.null(output)) {
      cat(line)
      flush(stdout())
    } else {
      cat(line, file = output)
      flush(output)
    }
  }

  repeat {
    line <- readLines(con_in, n = 1L, warn = FALSE)
    if (!length(line)) break
    line <- trimws(line)
    if (!nzchar(line)) next
    msg <- tryCatch(jsonlite::fromJSON(line, simplifyVector = FALSE), error = function(e) {
      emit(list(
        jsonrpc = "2.0", id = NULL,
        error = list(code = -32700L, message = paste("Parse error:", conditionMessage(e)))
      ))
      NULL
    })
    if (is.null(msg) || !is.list(msg)) next
    resp <- .mcp_handle_request(msg)
    if (!is.null(resp)) emit(resp)
  }
  invisible(0L)
}
