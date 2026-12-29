# Adapt the public single-message callback to the shared client dispatcher.
mcp_http_callback <- function(transport) {
  if (!is.function(transport)) stop("`transport` must be a function or NULL")
  tr <- new.env(parent = emptyenv())
  tr$type <- "http"
  tr$closed <- FALSE
  tr$alive <- function() !tr$closed
  tr$close <- function() tr$closed <- TRUE
  tr$send <- function(msg, deadline) invisible(transport(msg))
  tr$cancel <- function(id, reason) {
    transport(jsonrpc_request("notifications/cancelled", list(requestId = id, reason = reason)))
  }
  tr$exchange <- function(msg, dispatch, deadline, headers) {
    frame <- transport(msg)
    if (is.null(frame)) rlang::abort("MCP server returned an empty response", class = "mcp_transport_error")
    reply <- dispatch(frame)
    if (is.null(reply)) rlang::abort("Mismatched response id", class = "mcp_transport_error")
    reply
  }
  tr
}

#' MCP Streamable HTTP client
#'
#' Shares dispatch, validation and tool methods with [McpClient]. Supports
#' single-endpoint JSON and streaming responses. For a legacy two-endpoint
#' service see [McpSseClient].
#' @export
McpHttpClient <- R6::R6Class("McpHttpClient", inherit = McpClient,
  public = list(
    #' @field url The MCP endpoint URL.
    url = NULL,
    #' @field headers Extra HTTP headers.
    headers = NULL,

    #' @description Open a Streamable HTTP connection.
    #' @param url Endpoint URL.
    #' @param headers Extra HTTP headers.
    #' @param timeout Time limit in seconds.
    #' @param protocol_version Dated revision or `"auto"` for discovery.
    #' @param transport Optional function of a single JSON-RPC message.
    #' @param oauth Optional [mcp_oauth()] configuration.
    #' @param ... Client callbacks as in [create_mcp_client()].
    initialize = function(url, headers = list(), timeout = 120, protocol_version = "auto",
                          transport = NULL, oauth = NULL, ...) {
      self$url <- url
      self$headers <- headers
      if (!is.null(transport) && !is.null(oauth)) stop("OAuth requires the HTTP transport")
      wire <- if (is.null(transport)) mcp_http(url, headers, oauth, timeout) else
        mcp_http_callback(transport)
      super$initialize(command = NULL, transport = wire, timeout = timeout,
                       protocol_version = protocol_version, ...)
    }
  ),
  active = list(
    #' @field session_id Session identifier issued by a stateful server.
    session_id = function() private$tr$session,
    #' @field closed Whether this client has been closed.
    closed = function() !self$is_alive()
  )
)

#' Connect to an MCP server over Streamable HTTP
#'
#' @param url The single MCP endpoint, including any path.
#' @param headers Named list of additional HTTP headers. Redirects are disabled.
#' @param transport Optional function of a single JSON-RPC message returning a
#'   parsed response or NULL for notifications. It replaces HTTP for offline use.
#' @param oauth Optional [mcp_oauth()] configuration.
#' @inheritParams create_mcp_client
#' @return A connected [McpHttpClient].
#' @export
#' @examples
#' \donttest{
#' if (interactive()) {
#'   client <- create_mcp_http_client("https://gpsadb.gzdlab.com/mcp")
#'   client$call_tool_data("get_database_info")
#'   client$close()
#' }
#' }
create_mcp_http_client <- function(url, headers = list(), timeout = 120,
                                   protocol_version = "auto", transport = NULL, oauth = NULL,
                                   sampling_handler = NULL, elicitation_handler = NULL,
                                   roots_handler = NULL, on_notification = NULL,
                                   on_progress = NULL) {
  McpHttpClient$new(url, headers, timeout, protocol_version, transport, oauth,
                     sampling_handler = sampling_handler, elicitation_handler = elicitation_handler,
                     roots_handler = roots_handler, on_notification = on_notification,
                     on_progress = on_progress)
}
# Some Streamable HTTP servers answer a single request with an SSE stream.
# Return the last parsable JSON object carried on a `data:` line.
mcp_sse_payload <- function(text) {
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  data <- sub("^data:[[:space:]]?", "", lines[startsWith(lines, "data:")])
  data <- data[nzchar(data)]
  if (length(data) == 0) return(NULL)
  out <- NULL
  for (d in data) {
    msg <- mcp_deserialize(d)
    if (!is.null(msg)) out <- msg
  }
  out
}
