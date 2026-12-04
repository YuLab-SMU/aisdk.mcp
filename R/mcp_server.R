#' MCP Server
#'
#' Expose R functions as MCP tools to external clients.
#'
#' @name McpServer
#' @export
NULL

#' MCP Server R6 Class
#'
#' Serves R tools and resources via MCP protocol over stdio.
#'
#' @export
McpServer <- R6::R6Class(
  "McpServer",
  public = list(
    #' @field name Server name
    name = NULL,

    #' @field version Server version
    version = NULL,

    #' @field tools Registered tools
    tools = NULL,

    #' @field resources Registered resources
    resources = NULL,

    #' @description
    #' Create a new MCP Server
    #' @param name Server name
    #' @param version Server version
    #' @return A new McpServer object
    initialize = function(name = "r-mcp-server", version = "0.1.0") {
      self$name <- name
      self$version <- version
      self$tools <- list()
      self$resources <- list()
      invisible(self)
    },

    #' @description
    #' Add a tool to the server
    #' @param tool A Tool object from the SDK
    #' @return self (for chaining)
    add_tool = function(tool) {
      if (!inherits(tool, "Tool")) {
        stop("tool must be a Tool object")
      }
      self$tools[[tool$name]] <- tool
      invisible(self)
    },

    #' @description
    #' Add a resource to the server
    #' @param uri Resource URI
    #' @param name Resource name
    #' @param description Resource description
    #' @param mime_type MIME type
    #' @param read_fn Function that returns the resource content
    #' @return self (for chaining)
    add_resource = function(uri, name, description = "", mime_type = "text/plain", read_fn) {
      self$resources[[uri]] <- list(
        uri = uri,
        name = name,
        description = description,
        mimeType = mime_type,
        read_fn = read_fn
      )
      invisible(self)
    },

    #' @description
    #' Start listening for MCP requests on stdin/stdout.
    #' This is a blocking call.
    #'
    #' Requests are read from the PROCESS standard input. Under `Rscript`
    #' (both `Rscript file.R` and `Rscript -e`), `stdin()` is R's console, not
    #' the process stdin, and returns end-of-file at once -- a server launched
    #' by an MCP client then exits before reading a single request. The default
    #' therefore opens `file("stdin")`, once, and keeps it open.
    #' @param input A connection to read requests from. Defaults to the
    #'   process standard input; pass another connection to drive the server
    #'   from a file or a test.
    listen = function(input = NULL) {
      message("MCP Server '", self$name, "' listening on stdio...")
      if (is.null(input)) {
        input <- file("stdin")
      }
      if (!isOpen(input)) {
        open(input, "r")
        on.exit(close(input), add = TRUE)
      }

      while (TRUE) {
        line <- readLines(con = input, n = 1, warn = FALSE)

        if (length(line) == 0) {
          # EOF - client disconnected
          break
        }

        if (!nzchar(trimws(line))) {
          next
        }

        response <- private$handle_message(line)

        # Notifications don't get responses
        if (!is.null(response)) {
          private$send_response(response)
        }
      }

      message("MCP Server stopped.")
    },

    #' @description
    #' Process a single MCP message (for testing)
    #' @param json_str The JSON-RPC message
    #' @return The response, or NULL for notifications
    process_message = function(json_str) {
      private$handle_message(json_str)
    }
  ),

  private = list(
    initialized = FALSE,

    handle_message = function(json_str) {
      # Parse the message
      msg <- mcp_deserialize(json_str)

      if (is.null(msg)) {
        return(jsonrpc_error(JSONRPC_PARSE_ERROR, "Parse error", id = NULL))
      }

      # Check for valid JSON-RPC
      if (is.null(msg$method)) {
        return(jsonrpc_error(JSONRPC_INVALID_REQUEST, "Invalid Request", id = msg$id))
      }

      # Route to handler
      handler <- private$get_handler(msg$method)

      if (is.null(handler)) {
        # Check if this is a notification (no id)
        if (is.null(msg$id)) {
          return(NULL)
        }
        return(jsonrpc_error(JSONRPC_METHOD_NOT_FOUND, 
                            paste("Method not found:", msg$method), 
                            id = msg$id))
      }

      # Execute handler
      tryCatch({
        result <- handler(msg$params)
        # Notifications don't get responses
        if (is.null(msg$id)) {
          return(NULL)
        }
        jsonrpc_response(result, id = msg$id)
      }, error = function(e) {
        jsonrpc_error(JSONRPC_INTERNAL_ERROR, conditionMessage(e), id = msg$id)
      })
    },

    get_handler = function(method) {
      handlers <- list(
        "initialize" = private$handle_initialize,
        "ping" = private$handle_ping,
        "notifications/initialized" = private$handle_initialized,
        "tools/list" = private$handle_tools_list,
        "tools/call" = private$handle_tools_call,
        "resources/list" = private$handle_resources_list,
        "resources/read" = private$handle_resources_read
      )
      handlers[[method]]
    },

    handle_initialize = function(params) {
      # Answer with the version the client asked for when this server speaks
      # it (the methods implemented here are unchanged across these
      # revisions), otherwise with the newest one it does speak; the client
      # decides whether it can continue.
      requested <- params$protocolVersion %||% ""
      version <- if (requested %in% MCP_SERVER_PROTOCOL_VERSIONS) {
        requested
      } else {
        MCP_SERVER_PROTOCOL_VERSIONS[[length(MCP_SERVER_PROTOCOL_VERSIONS)]]
      }
      list(
        protocolVersion = version,
        serverInfo = list(
          name = self$name,
          version = self$version
        ),
        # MCP spec: each declared capability is an OBJECT. jsonlite renders an
        # empty unnamed R list as `[]` (array), which the official MCP SDK
        # (2.x, as used by dsh) rejects with "expected object, received
        # array" — so an empty capability must be an explicitly named empty
        # list, and undeclared capabilities must be omitted, never `null`.
        capabilities = {
          caps <- list()
          if (length(self$tools) > 0) {
            caps$tools <- structure(list(), names = character(0))
          }
          if (length(self$resources) > 0) {
            caps$resources <- structure(list(), names = character(0))
          }
          caps
        }
      )
    },

    handle_initialized = function(params) {
      private$initialized <- TRUE
      NULL
    },

    # MCP requires every party to answer `ping` with an empty result; without
    # it clients that keep the connection alive this way saw "Method not found".
    handle_ping = function(params) {
      structure(list(), names = character(0))
    },

    handle_tools_list = function(params) {
      tool_defs <- lapply(self$tools, function(t) {
        list(
          name = t$name,
          description = t$description,
          inputSchema = t$parameters
        )
      })
      list(tools = unname(tool_defs))
    },

    handle_tools_call = function(params) {
      tool_name <- params$name
      arguments <- params$arguments %||% list()

      tool <- self$tools[[tool_name]]
      if (is.null(tool)) {
        stop("Unknown tool: ", tool_name)
      }

      # Execute the tool with R-level standard output diverted. stdout IS the
      # protocol channel: anything a tool prints (print(), cat(), a package's
      # progress lines) would otherwise land between JSON-RPC messages, and a
      # conforming client rejects the stream. What the tool printed is kept
      # and returned as an extra text item after the result.
      printed <- character()
      sink_con <- textConnection("printed", open = "w", local = TRUE)
      sink(sink_con, type = "output")
      result <- tryCatch({
        tool$run(arguments)
      }, error = function(e) {
        list(
          content = list(
            list(type = "text", text = paste("Error:", conditionMessage(e)))
          ),
          isError = TRUE
        )
      }, finally = {
        sink(type = "output")
        close(sink_con)
      })

      out <- if (is.list(result) && !is.null(result$content)) {
        result
      } else {
        list(
          content = list(
            list(type = "text", text = mcp_text_value(result))
          )
        )
      }
      if (length(printed) && any(nzchar(printed))) {
        out$content <- c(out$content, list(list(
          type = "text",
          text = paste0("[printed output]\n", paste(printed, collapse = "\n"))
        )))
      }
      out
    },

    handle_resources_list = function(params) {
      resource_defs <- lapply(self$resources, function(r) {
        list(
          uri = r$uri,
          name = r$name,
          description = r$description,
          mimeType = r$mimeType
        )
      })
      list(resources = unname(resource_defs))
    },

    handle_resources_read = function(params) {
      uri <- params$uri
      resource <- self$resources[[uri]]

      if (is.null(resource)) {
        stop("Unknown resource: ", uri)
      }

      content <- resource$read_fn()

      list(
        contents = list(
          list(
            uri = uri,
            mimeType = resource$mimeType,
            text = as.character(content)
          )
        )
      )
    },

    send_response = function(response) {
      json_str <- mcp_serialize(response)
      cat(json_str, "\n", sep = "")
      flush(stdout())
    }
  )
)

#' Create an MCP Server
#'
#' Convenience function to create an MCP server.
#'
#' @param name Server name
#' @param version Server version
#' @return An McpServer object
#' @export
#'
#' @examples
#' \donttest{
#' if (interactive()) {
#' # Create a server with a custom tool
#' server <- create_mcp_server("my-r-server")
#'
#' # Add a tool
#' server$add_tool(tool(
#'   name = "calculate",
#'   description = "Perform a calculation",
#'   parameters = z_object(
#'     expression = z_string(description = "R expression to evaluate")
#'   ),
#'   execute = function(args) {
#'     eval(parse(text = args$expression))
#'   }
#' ))
#'
#' # Start listening (blocking)
#' server$listen()
#' }
#' }
create_mcp_server <- function(name = "r-mcp-server", version = "0.1.0") {
  McpServer$new(name, version)
}


# Protocol revisions this server answers to, oldest first.
MCP_SERVER_PROTOCOL_VERSIONS <- c("2024-11-05", "2025-03-26", "2025-06-18")

# One text string for a tool's return value: a character vector is joined by
# newlines (as.character() on a list used to produce a deparsed "list(...)").
mcp_text_value <- function(x) {
  if (is.null(x)) {
    return("")
  }
  if (is.character(x)) {
    return(paste(x, collapse = "\n"))
  }
  if (is.atomic(x)) {
    return(paste(format(x), collapse = "\n"))
  }
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"))
}
