#' Legacy HTTP + SSE client
#'
#' For new endpoints use [create_mcp_http_client()].
#' @export
McpSseClient <- R6::R6Class("McpSseClient", inherit = McpClient,
  public = list(
    #' @field endpoint Same-origin POST endpoint received on the SSE stream.
    endpoint = NULL,
    #' @field auth_headers Headers supplied to the constructor.
    auth_headers = NULL,
    #' @description Open a persistent SSE stream and negotiate the legacy protocol.
    #' @param url Legacy SSE endpoint.
    #' @param headers Named list of additional HTTP headers.
    #' @param timeout Time limit in seconds.
    #' @param ... Optional client callbacks as in [create_mcp_client()].
    initialize = function(url, headers = list(), timeout = 60, ...) {
      tr <- mcp_http(url, headers, NULL, timeout, legacy = TRUE)
      super$initialize(command = NULL, transport = tr, timeout = timeout,
                       protocol_version = "2024-11-05", ...)
      self$endpoint <- tr$endpoint
      self$auth_headers <- headers
    }
  )
)

#' Connect to a legacy HTTP + SSE endpoint
#' @inheritParams create_mcp_http_client
#' @param ... Optional client callbacks as in [create_mcp_client()].
#' @return A connected [McpSseClient].
#' @export
create_mcp_sse_client <- function(url, headers = list(), timeout = 60, ...) {
  McpSseClient$new(url, headers, timeout, ...)
}
