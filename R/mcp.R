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
#'   delegates to `mcptools::mcp_server(tools = metacheck_mcp_tools())`, without
#'   mcptools' own tools for R sessions; otherwise it runs a built-in JSON-RPC
#'   2.0 MCP stdio server using `jsonlite`. Both offer the same four tools,
#'   with the same names.
#'
#' The tool `metacheck_check_paper` reads the file with [read()], so it takes
#' a JSON, single-paper `.bibr` archive, XML or Word (.docx) file. A PDF or a
#' web page cannot be read: convert it first with [convert()]. A file that is
#' not there or cannot be read gives an error, not an empty result.
#'
#' @name metacheck_mcp
NULL

.mcp_protocol_version <- "2024-11-05"

# What each tool does, as the assistant reads it; the same for both servers.
.mcp_descriptions <- c(
  list_modules = "List available metacheck check modules with titles and descriptions.",
  module_help = "Return documentation and metadata for a metacheck module.",
  check_paper = paste(
    "Run one or more metacheck modules on a paper in a local file: a JSON, single-paper .bibr archive, XML or Word (.docx) file.",
    "A PDF or a web page cannot be read; it must first be converted to JSON with metacheck's convert() in R (or to .bibr with bibr)."),
  check_text = "Run one or more metacheck modules directly on raw manuscript text."
)
.mcp_path_description <- "Path to the manuscript file (.json, .bibr, .xml or .docx)."

# The name of each tool starts with "metacheck_", in both servers, so that an
# assistant connected to several servers can tell them apart. A name without
# it (as in the first version of the built-in server) is accepted too.
.mcp_tool_name <- function(name) sub("^metacheck_", "", name)

# The paper in one file, for the tool check_paper. read() only warns about a
# file it cannot read (a PDF, a web page, a file that is not there) and gives
# an empty paper, which each module then reports as "There was no text to
# check", with traffic light "na": an assistant took that for a checked paper.
# Here each of these is an error, with the reason.
.mcp_read_paper <- function(path) {
  if (!nzchar(trimws(path))) stop("'path' is required", call. = FALSE)
  if (dir.exists(path)) stop("Give the path of one file, not of a folder: ", path, call. = FALSE)
  if (!file.exists(path)) stop("There is no file at ", path, call. = FALSE)
  if (!grepl("\\.(json|xml|docx|bibr)$", path, ignore.case = TRUE)) {
    stop("Metacheck reads JSON, .bibr, XML and Word (.docx) files, not ", basename(path),
         ". Convert a PDF or a web page first with convert(), and check the ",
         "file it saves.", call. = FALSE)
  }
  if (grepl("\\.bibr$", path, ignore.case = TRUE) || is_bibr_archive(path)) {
    insp <- inspect_bibr_archive(path)
    if (!identical(insp$papers, 1L)) {
      stop("metacheck_check_paper requires a single-paper .bibr archive, got ",
           insp$papers, " papers in ", basename(path), call. = FALSE)
    }
  }
  warned <- character(0)
  paper <- withCallingHandlers(read(path), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
  })
  if (!inherits(paper, "scivrs_paper") || !NROW(paper$text)) {
    stop("Could not read ", basename(path),
         if (length(warned)) paste0(": ", paste(warned, collapse = "; ")), call. = FALSE)
  }
  paper
}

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
      name = "metacheck_list_modules",
      description = .mcp_descriptions[["list_modules"]],
      inputSchema = list(
        type = "object",
        properties = stats::setNames(list(), character(0)),
        additionalProperties = FALSE
      )
    ),
    list(
      name = "metacheck_module_help",
      description = .mcp_descriptions[["module_help"]],
      inputSchema = list(
        type = "object",
        properties = list(
          module = list(type = "string", description = "Module name (e.g. 'funding_check').")
        ),
        required = list("module"),
        additionalProperties = FALSE
      )
    ),
    list(
      name = "metacheck_check_paper",
      description = .mcp_descriptions[["check_paper"]],
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(type = "string", description = .mcp_path_description),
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
      name = "metacheck_check_text",
      description = .mcp_descriptions[["check_text"]],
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
  asked <- name
  name <- .mcp_tool_name(name)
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
    if (!length(mods)) stop("'modules' must be a non-empty character vector")
    paper <- .mcp_read_paper(path)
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

  stop(sprintf("Unknown tool: %s", asked))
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
#' @rdname metacheck_mcp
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
      description = .mcp_descriptions[["list_modules"]],
      arguments = list()
    ),
    ellmer::tool(
      fun = function(module) to_json(.mcp_run_tool("module_help", list(module = module))),
      name = "metacheck_module_help",
      description = .mcp_descriptions[["module_help"]],
      arguments = list(
        module = ellmer::type_string("Module name (e.g. 'funding_check').")
      )
    ),
    ellmer::tool(
      fun = function(path, modules) {
        to_json(.mcp_run_tool("check_paper", list(path = path, modules = modules)))
      },
      name = "metacheck_check_paper",
      description = .mcp_descriptions[["check_paper"]],
      arguments = list(
        path = ellmer::type_string(.mcp_path_description),
        modules = ellmer::type_array(ellmer::type_string(), "Module names to run in order.")
      )
    ),
    ellmer::tool(
      fun = function(text, modules, title = "Draft Manuscript") {
        to_json(.mcp_run_tool("check_text", list(text = text, modules = modules, title = title)))
      },
      name = "metacheck_check_text",
      description = .mcp_descriptions[["check_text"]],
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
#'   is installed, delegates to `mcptools::mcp_server(tools = metacheck_mcp_tools())`,
#'   without mcptools' own tools for R sessions (`session_tools = FALSE`).
#'   Otherwise runs metacheck's built-in stdio JSON-RPC 2.0 MCP loop.
#' @param input optional connection to read JSON-RPC lines from (defaults to
#'   `file("stdin")`).
#' @param output optional connection to write JSON-RPC responses to (defaults
#'   to `stdout()`).
#'
#' @rdname metacheck_mcp
#' @returns invisibly returns `0L`.
#' @export
metacheck_mcp_server <- function(use_mcptools = TRUE, input = NULL, output = NULL) {
  if (isTRUE(use_mcptools) && is.null(input) && is.null(output) &&
      requireNamespace("mcptools", quietly = TRUE)) {
    # mcptools adds two tools of its own (list_r_sessions and
    # select_r_session), which let the assistant work in an R session the
    # user shared; a server that runs metacheck's checks does not need them
    args <- list(tools = metacheck_mcp_tools())
    if ("session_tools" %in% names(formals(mcptools::mcp_server))) args$session_tools <- FALSE
    return(do.call(mcptools::mcp_server, args))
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
