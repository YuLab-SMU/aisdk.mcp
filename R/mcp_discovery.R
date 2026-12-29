#' @title Discover MCP servers
#' @description
#' Service discovery and dynamic composition for MCP (Model Context Protocol)
#' servers. Supports the MCP Registry, mDNS/DNS-SD discovery and
#' hot-swapping of tools at runtime.
#' @name mcp_discover
NULL

#' @title MCP Discovery Class
#' @description
#' R6 class for discovering MCP servers on the local network using
#' mDNS/DNS-SD (Bonjour) protocol.
#' @export
McpDiscovery <- R6::R6Class(

  "McpDiscovery",

  public = list(
    #' @field discovered List of discovered MCP endpoints.
    discovered = NULL,

    #' @field registry_url URL of the remote MCP registry.
    registry_url = NULL,

    #' @description
    #' Create a new MCP Discovery instance.
    #' @param registry_url Optional URL for remote MCP registry.
    #' @return A new McpDiscovery object.
    initialize = function(registry_url = NULL) {
      self$discovered <- list()
      self$registry_url <- registry_url %||% getOption("aisdk.mcp_registry", "https://registry.modelcontextprotocol.io")
      invisible(self)
    },

    #' @description
    #' Scan the local network for MCP servers.
    #' @param timeout_seconds How long to scan for services.
    #' @param service_type The mDNS service type to look for.
    #' @return A data frame of discovered services.
    scan_network = function(timeout_seconds = 5, service_type = "_mcp._tcp") {
      mcp_check_timeout(timeout_seconds)
      if (!mcp_string(service_type) || !grepl("^_[[:alnum:]-]+[.]_(tcp|udp)$", service_type)) {
        stop("Invalid DNS-SD service type")
      }
      # Check for dns-sd or avahi-browse availability
      dns_sd <- Sys.which("dns-sd")
      avahi <- Sys.which("avahi-browse")

      if (nchar(dns_sd) > 0) {
        services <- private$scan_with_dns_sd(service_type, timeout_seconds)
      } else if (nchar(avahi) > 0) {
        services <- private$scan_with_avahi(service_type, timeout_seconds)
      } else {
        services <- mcp_empty_endpoints()
      }

      # Update discovered list
      for (i in seq_len(nrow(services))) {
        key <- paste0(services$host[i], ":", services$port[i])
        self$discovered[[key]] <- as.list(services[i, ])
      }

      services
    },

    #' @description
    #' Register a known MCP endpoint manually.
    #' @param name Service name.
    #' @param host Hostname or IP address.
    #' @param port Port number.
    #' @param capabilities Optional list of capabilities.
    #' @return Self (invisibly).
    register = function(name, host, port, capabilities = NULL) {
      key <- paste0(host, ":", port)
      self$discovered[[key]] <- list(
        name = name,
        host = host,
        port = port,
        capabilities = capabilities,
        registered_at = Sys.time()
      )
      invisible(self)
    },

    #' @description
    #' Query a discovered server for its capabilities.
    #' @param host Hostname or IP.
    #' @param port Port number.
    #' @return A list of server capabilities.
    #' @param path HTTP endpoint path.
    #' @param scheme URL scheme.
    #' @param ... Additional options for [create_mcp_http_client()].
    query_capabilities = function(host, port, path = "/mcp", scheme = "http", ...) {
      url <- sprintf("%s://%s:%d%s", scheme, host, port, path)
      client <- create_mcp_http_client(url, ...)
      on.exit(client$close())
      if (identical(client$protocol_version, mcp_modern) && is.null(client$server_info)) {
        client$discover()
      }
      client$capabilities
    },

    #' @description
    #' List all discovered MCP endpoints.
    #' @return A data frame of endpoints.
    list_endpoints = function() {
      if (length(self$discovered) == 0) {
        return(data.frame(
          name = character(),
          host = character(),
          port = integer(),
          stringsAsFactors = FALSE
        ))
      }

      do.call(rbind, lapply(self$discovered, function(x) {
        data.frame(
          name = x$name %||% "unknown",
          host = x$host,
          port = x$port,
          stringsAsFactors = FALSE
        )
      }))
    },

    #' @description
    #' Search the MCP registry.
    #' @param query Search query.
    #' @param cursor Opaque cursor from a previous response.
    #' @return Registry response with servers and pagination metadata.
    search_registry = function(query, cursor = NULL) {
      req <- mcp_registry_request(self$registry_url, query, cursor)
      httr2::resp_body_json(httr2::req_perform(req), simplifyVector = FALSE)
    },

    #' @description
    #' Print method for McpDiscovery.
    print = function() {
      cat("<McpDiscovery>\n")
      cat("  Discovered endpoints:", length(self$discovered), "\n")
      cat("  Registry URL:", self$registry_url, "\n")
      invisible(self)
    }
  ),

  private = list(
    scan_with_dns_sd = function(service_type, timeout) {
      deadline <- mcp_now() + timeout
      records <- mcp_browse("dns-sd", c("-B", service_type, "local"), timeout / 2)
      lines <- grep("\\bAdd\\b", records, value = TRUE)
      entries <- list()
      for (line in lines) {
        if (mcp_now() >= deadline) break
        name <- sub("^.*_tcp[.]?[[:space:]]+", "", line)
        details <- mcp_browse("dns-sd", c("-L", name, service_type, "local"),
                              min(1, deadline - mcp_now()))
        matched <- regmatches(details, regexec("reached at ([^ ]+):([0-9]+)", details))
        for (entry in matched) {
          if (length(entry) == 3L) {
            entries[[name]] <- data.frame(name = name, host = entry[2L], port = as.integer(entry[3L]))
          }
        }
      }
      if (length(entries)) do.call(rbind, entries) else mcp_empty_endpoints()
    },
    scan_with_avahi = function(service_type, timeout) {
      lines <- mcp_browse("avahi-browse", c("-t", "-r", "-p", service_type), timeout)
      rows <- strsplit(grep("^=;", lines, value = TRUE), ";", fixed = TRUE)
      entries <- lapply(Filter(function(x) length(x) >= 9L, rows), function(x) {
        data.frame(name = x[4L], host = x[7L], port = as.integer(x[9L]))
      })
      if (length(entries)) do.call(rbind, entries) else mcp_empty_endpoints()
    }
  )
)

mcp_registry_request <- function(registry_url, query, cursor) {
  req <- httr2::request(registry_url) |>
    httr2::req_url_path_append("v0.1", "servers") |>
    httr2::req_url_query(search = query) |>
    httr2::req_timeout(10)
  if (!is.null(cursor)) req <- httr2::req_url_query(req, cursor = cursor)
  req
}

mcp_empty_endpoints <- function() data.frame(name = character(), host = character(), port = integer())

mcp_browse <- function(command, args, timeout) {
  p <- processx::process$new(command, args, stdout = "|", stderr = "|")
  on.exit(if (p$is_alive()) p$kill())
  deadline <- mcp_now() + timeout
  result <- character()
  repeat {
    result <- c(result, p$read_output_lines())
    p$read_error(n = 8192L)
    if (!p$is_alive() || mcp_now() >= deadline ||
        ("-L" %in% args && any(grepl("reached at", result)))) break
    p$poll_io(50L)
  }
  result
}

#' @title MCP Router Class
#' @description
#' A virtual MCP server that aggregates tools from multiple downstream
#' MCP servers into a unified interface. Supports hot-swapping and
#' skill negotiation.
#' @export
McpRouter <- R6::R6Class(
  "McpRouter",

  public = list(
    #' @field clients List of connected MCP clients.
    clients = NULL,

    #' @field tool_map Mapping of tool names to their source clients.
    tool_map = NULL,

    #' @field capabilities Aggregated capabilities from all clients.
    capabilities = NULL,

    #' @description
    #' Create a new MCP Router.
    #' @return A new McpRouter object.
    initialize = function() {
      self$clients <- list()
      self$tool_map <- list()
      self$capabilities <- list(tools = list(), resources = list())
      invisible(self)
    },

    #' @description
    #' Add an MCP client to the router.
    #' @param name Unique name for this client.
    #' @param client An McpClient object.
    #' @return Self (invisibly).
    add_client = function(name, client) {
      if (!inherits(client, "McpClient")) {
        rlang::abort("client must be an McpClient object")
      }

      if (!mcp_nonempty(name)) stop("Supply a unique client name")
      previous <- self$clients[[name]]
      if (!is.null(previous) && !identical(previous, client)) previous$close()
      self$clients[[name]] <- client

      # Refresh tool mappings
      private$refresh_tools()

      invisible(self)
    },

    #' @description
    #' Connect to an MCP server and add it to the router.
    #' @param name Unique name for this connection.
    #' @param command Command to run the MCP server.
    #' @param args Command arguments.
    #' @param env Environment variables.
    #' @param inherit_env Logical. Passed to [McpClient]; `FALSE` (default) keeps
    #'   this session's secrets out of the spawned server's environment.
    #' @return Self (invisibly).
    #' @param ... Other options for [create_mcp_client()].
    connect = function(name, command, args = character(), env = NULL,
                       inherit_env = FALSE, ...) {
      client <- McpClient$new(command, args, env, inherit_env = inherit_env, ...)
      self$add_client(name, client)
      invisible(self)
    },

    #' @description
    #' Remove an MCP client from the router (hot-swap out).
    #' @param name Name of the client to remove.
    #' @return Self (invisibly).
    remove_client = function(name) {
      if (!is.null(self$clients[[name]])) {
        # Close the client connection
        tryCatch(
          self$clients[[name]]$close(),
          error = function(e) NULL
        )
        self$clients[[name]] <- NULL

        # Refresh tool mappings
        private$refresh_tools()
      }

      invisible(self)
    },

    #' @description
    #' List all available tools across all connected clients.
    #' @return A list of tool definitions.
    list_tools = function() {
      self$capabilities$tools
    },

    #' @description
    #' Call a tool, routing to the appropriate client.
    #' @param name Tool name.
    #' @param arguments Tool arguments.
    #' @return The tool result.
    call_tool = function(name, arguments = list()) {
      if (is.null(self$tool_map[[name]])) {
        rlang::abort(paste0("Tool not found: ", name))
      }

      client_name <- self$tool_map[[name]]
      client <- self$clients[[client_name]]

      if (is.null(client) || !client$is_alive()) {
        rlang::abort(paste0("Client '", client_name, "' is not available"))
      }

      client$call_tool(private$source_names[[name]], arguments)
    },

    #' @description
    #' Get all tools as SDK Tool objects for use with generate_text.
    #' @return A list of Tool objects.
    as_sdk_tools = function() mcp_sdk_tools(self, self$list_tools()),

    #' @description Refresh the routing table after a tools/list_changed notification.
    refresh = function() {
      private$refresh_tools()
      invisible(self)
    },

    #' @description
    #' Negotiate capabilities with a specific client.
    #' @param client_name Name of the client.
    #' @return A list of negotiated capabilities.
    negotiate = function(client_name) {
      client <- self$clients[[client_name]]
      if (is.null(client)) {
        return(NULL)
      }

      list(
        name = client_name,
        server_info = client$server_info,
        capabilities = client$capabilities,
        tools = client$list_tools()
      )
    },

    #' @description
    #' Get router status.
    #' @return A list with status information.
    status = function() {
      client_status <- lapply(names(self$clients), function(name) {
        client <- self$clients[[name]]
        list(
          name = name,
          alive = client$is_alive(),
          tools = sum(vapply(self$tool_map, identical, logical(1), name))
        )
      })

      list(
        total_clients = length(self$clients),
        active_clients = sum(vapply(client_status, function(x) x$alive, logical(1))),
        total_tools = length(self$tool_map),
        clients = client_status
      )
    },

    #' @description
    #' Close all client connections.
    close = function() {
      for (name in names(self$clients)) {
        tryCatch(
          self$clients[[name]]$close(),
          error = function(e) NULL
        )
      }
      self$clients <- list()
      self$tool_map <- list()
      self$capabilities <- list(tools = list(), resources = list())
      invisible(self)
    },

    #' @description
    #' Print method for McpRouter.
    print = function() {
      status <- self$status()
      cat("<McpRouter>\n")
      cat("  Clients:", status$total_clients, "(", status$active_clients, "active )\n")
      cat("  Tools:", status$total_tools, "\n")
      invisible(self)
    }
  ),

  private = list(
    source_names = list(),
    refresh_tools = function() {
      private$source_names <- list()
      self$tool_map <- list()
      self$capabilities$tools <- list()

      for (name in names(self$clients)) {
        client <- self$clients[[name]]
        if (!is.null(client) && client$is_alive()) {
          tryCatch({
            tools <- client$list_tools()
            for (tool in tools) {
              tool_name <- tool$name
              # Prefix with client name if there's a conflict
              if (!is.null(self$tool_map[[tool_name]])) {
                tool_name <- paste0(name, "_", tool_name)
              }
              candidate <- tool_name
              suffix <- 1L
              while (!is.null(self$tool_map[[tool_name]])) {
                suffix <- suffix + 1L
                tool_name <- paste0(candidate, "_", suffix)
              }
              private$source_names[[tool_name]] <- tool$name
              tool$name <- tool_name
              self$tool_map[[tool_name]] <- name
              self$capabilities$tools[[tool_name]] <- tool
            }
          }, error = function(e) {
            message("Failed to get tools from ", name, ": ", conditionMessage(e))
          })
        }
      }
    }
  )
)

#' @title Create MCP Discovery
#' @description
#' Factory function to create an MCP discovery instance.
#' @param registry_url Optional URL for remote MCP registry.
#' @return An McpDiscovery object.
#' @export
#' @examples
#' \donttest{
#' if (interactive()) {
#' # Create discovery instance
#' discovery <- mcp_discover()
#'
#' # Scan local network
#' services <- discovery$scan_network()
#'
#' # Register a known endpoint
#' discovery$register("my-server", "localhost", 3000)
#'
#' # List all discovered endpoints
#' discovery$list_endpoints()
#' }
#' }
mcp_discover <- function(registry_url = NULL) {
  McpDiscovery$new(registry_url)
}

#' @title Create MCP Router
#' @description
#' Factory function to create an MCP router for aggregating multiple servers.
#' @return An McpRouter object.
#' @export
#' @examples
#' \donttest{
#' if (interactive()) {
#' # Create router
#' router <- mcp_router()
#'
#' router$connect("local", "Rscript", c("--vanilla", "server.R"))
#' router$list_tools()
#' tools <- router$as_sdk_tools()
#' router$remove_client("local")
#' router$close()
#' }
#' }
mcp_router <- function() {
  McpRouter$new()
}
