# The wire vocabulary is shared by both client transports and the server.
mcp_modern <- "2026-07-28"
mcp_legacy_versions <- c("2025-11-25", "2025-06-18", "2025-03-26", "2024-11-05")
mcp_versions <- c(mcp_modern, mcp_legacy_versions)
mcp_version_key <- "io.modelcontextprotocol/protocolVersion"
mcp_caps_key <- "io.modelcontextprotocol/clientCapabilities"
mcp_client_key <- "io.modelcontextprotocol/clientInfo"
mcp_server_key <- "io.modelcontextprotocol/serverInfo"
mcp_subscription_key <- "io.modelcontextprotocol/subscriptionId"
mcp_level_key <- "io.modelcontextprotocol/logLevel"
mcp_cacheable <- c("server/discover", "tools/list", "resources/list",
                   "resources/templates/list", "resources/read", "prompts/list",
                   "skills/list", "skills/get", "resources/directory/read")
mcp_levels <- c("debug", "info", "notice", "warning", "error", "critical",
                "alert", "emergency")

`%||%` <- function(x, y) if (is.null(x)) y else x

mcp_string <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
mcp_nonempty <- function(x) mcp_string(x) && nzchar(x)
mcp_id <- function(x) mcp_string(x) ||
  (is.numeric(x) && length(x) == 1L && is.finite(x) && x == trunc(x))
mcp_same_id <- function(a, b) {
  mcp_id(a) && mcp_id(b) && is.character(a) == is.character(b) && a == b
}
mcp_is_object <- function(x) is.list(x) && !is.null(names(x))
mcp_array <- function(x) is.list(x) && is.null(names(x))
mcp_object <- function(x = NULL) {
  if (is.null(x) || (is.list(x) && !length(x))) {
    return(structure(list(), names = character()))
  }
  if (!mcp_is_object(x) || anyNA(names(x)) || any(!nzchar(names(x))) ||
      anyDuplicated(names(x))) {
    stop("Expected a named list with unique keys for a JSON object", call. = FALSE)
  }
  x
}

mcp_check_timeout <- function(x) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x <= 0) {
    stop("timeout must be a positive number of seconds")
  }
  x
}
mcp_now <- function() unname(proc.time()[["elapsed"]])
mcp_remaining <- function(deadline) {
  left <- deadline - mcp_now()
  if (left <= 0) rlang::abort("MCP response timeout", class = "mcp_timeout")
  left
}

mcp_fail <- function(code, message, data = NULL) {
  rlang::abort(message, class = "mcp_rpc_error", code = as.integer(code), data = data)
}
mcp_invalid <- function(message) mcp_fail(JSONRPC_INVALID_PARAMS, message)
mcp_require <- function(ok, message) if (!isTRUE(ok)) mcp_invalid(message)
mcp_unwrap <- function(response) {
  error <- response[["error"]]
  if (!is.null(error)) {
    if (!mcp_is_object(error) || !is.numeric(error$code) || !mcp_string(error$message)) {
      stop("Malformed MCP error")
    }
    mcp_fail(error$code, error$message, error$data)
  }
  if (!mcp_is_object(response$result)) stop("Malformed MCP result")
  response$result
}

mcp_meta <- function(caps, info) {
  meta <- mcp_object()
  meta[[mcp_version_key]] <- mcp_modern
  meta[[mcp_caps_key]] <- mcp_object(caps)
  meta[[mcp_client_key]] <- info
  meta
}

mcp_result <- function(value, method, info, ttl_ms = 0, scope = "private") {
  value$resultType <- value$resultType %||% "complete"
  value[["_meta"]][[mcp_server_key]] <- info
  if (method %in% mcp_cacheable && identical(value$resultType, "complete")) {
    value$ttlMs <- ttl_ms
    value$cacheScope <- scope
  }
  value
}

mcp_error_result <- function(message) {
  list(content = list(list(type = "text", text = paste("Error:", message))),
       isError = TRUE)
}

mcp_schema <- function(schema) {
  if (!is.list(schema)) return(schema)
  # Strip SDK classes without throwing away array or object identity.
  out <- lapply(schema, mcp_schema)
  # In hand-written schemas a parameter map is often list(), and a single
  # required name is often a length-one character vector. Preserve wire types.
  if (identical(out[["type"]], "object")) {
    if ("properties" %in% names(out)) out$properties <- mcp_object(out$properties)
    if (is.character(out[["required"]])) out$required <- as.list(unname(out$required))
  }
  out
}

# Schema documents from another process are data. Never resolve an external
# reference through the validator or treat a JSON scalar as a local filename.
mcp_check_schema <- function(schema) {
  walk <- function(node, depth) {
    if (depth > 64L) stop("Schema exceeds nesting limit")
    if (!is.list(node)) return()
    for (key in c("$ref", "$dynamicRef", "$recursiveRef")) {
      ref <- node[[key]]
      if (is.character(ref) && !startsWith(ref, "#")) {
        stop("Only local JSON Schema references are supported")
      }
    }
    for (x in node) walk(x, depth + 1L)
  }
  if (!mcp_is_object(schema)) stop("Expected an object schema")
  walk(schema, 0L)
  invisible(schema)
}

mcp_validate <- function(value, schema, what = "arguments") {
  mcp_check_schema(schema)
  json <- as.character(mcp_serialize(value))
  spec <- as.character(mcp_serialize(schema))
  valid <- jsonvalidate::json_validate(json, spec, verbose = TRUE, engine = "ajv")
  if (!isTRUE(valid)) {
    error <- attr(valid, "errors")
    path <- error$instancePath %||% error$dataPath %||% ""
    msg <- error$message %||% "Schema mismatch"
    stop(sprintf("Invalid %s%s: %s", what, path[1L], msg[1L]), call. = FALSE)
  }
  invisible(value)
}

mcp_capabilities <- function(sampling, elicitation, roots) {
  caps <- mcp_client_capabilities(is.function(sampling))
  if (is.function(elicitation)) caps$elicitation <- list(form = mcp_object(), url = mcp_object())
  if (is.function(roots)) caps$roots <- mcp_object()
  caps
}

mcp_input_response <- function(request, handlers) {
  # An untrusted numeric index must never select a callback by position.
  mcp_require(mcp_is_object(request) && mcp_nonempty(request[["method"]]), "Invalid input method")
  method <- request[["method"]]
  fn <- handlers[[method]]
  if (!is.function(fn)) mcp_fail(JSONRPC_METHOD_NOT_FOUND, paste("No handler for", method))
  params <- request[["params"]] %||% mcp_object()
  mcp_require(mcp_is_object(params), "Expected an input parameters object")
  value <- fn(params)
  if (!mcp_is_object(value)) stop("A client handler must return a named list")
  if (method == "elicitation/create") {
    mcp_require(mcp_string(value[["action"]]) && value$action %in% c("accept", "decline", "cancel"),
                "Invalid elicitation action")
    if (value$action == "accept" && !is.null(params$requestedSchema)) {
      value$content <- mcp_object(value$content)
      mcp_validate(value$content, params$requestedSchema, "elicitation response")
    }
  }
  value
}

mcp_response_for <- function(msg, handlers) {
  if (identical(msg$method, "ping")) return(jsonrpc_response(mcp_object(), msg$id))
  tryCatch(jsonrpc_response(mcp_input_response(msg, handlers), msg$id),
           mcp_rpc_error = function(e) jsonrpc_error(e$code, conditionMessage(e), msg$id),
           error = function(e) jsonrpc_error(JSONRPC_INTERNAL_ERROR, "Client handler failed", msg$id))
}
