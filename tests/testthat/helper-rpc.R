# Exercise real client dispatch without launching a process for wire edge cases.
loopback_client <- function(exchange, ...) {
  wire <- new.env(parent = emptyenv())
  wire$type <- "stdio"
  wire$alive <- function() !isTRUE(wire$closed)
  wire$close <- function() wire$closed <- TRUE
  wire$exchange <- function(msg, dispatch, deadline, headers) exchange(msg, dispatch)
  McpClient$new(NULL, transport = wire, protocol_version = mcp_modern, ...)
}

rpc <- function(server, method, params = mcp_object(), id = 1L) {
  server$process_message(mcp_serialize(jsonrpc_request(method, params, id)))
}

fixture_client <- function(...) {
  root <- normalizePath(test_path("..", ".."))
  dev <- file.exists(file.path(root, "R", "mcp_server.R"))
  args <- c("--vanilla", normalizePath(test_path("fixtures", "server.R")), if (dev) root)
  create_mcp_client(file.path(R.home("bin"), "Rscript"), args,
    env = c(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)), ...)
}
