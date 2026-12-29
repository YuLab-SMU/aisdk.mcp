mcp_header_name <- function(x) grepl("^[a-zA-Z0-9!#$%&'*+.^_`|~-]+\\z", x, perl = TRUE)

mcp_validate_headers <- function(headers) {
  if (anyDuplicated(tolower(names(headers))) || !all(mcp_header_name(names(headers))) ||
      !all(vapply(headers, function(x) mcp_string(x) && !grepl("[\\r\\n]", x, perl = TRUE),
                  logical(1)))) stop("Invalid or duplicate HTTP header")
  invisible(headers)
}

mcp_header_map <- function(schema) {
  fields <- list()
  walk <- function(node, path, allowed) {
    if (!is.list(node)) return()
    header <- node[["x-mcp-header"]]
    if ("x-mcp-header" %in% names(node)) {
      if (!allowed || !length(path) || !mcp_nonempty(header) ||
          !mcp_header_name(header) ||
          !mcp_string(node$type) || !node$type %in% c("integer", "string", "boolean") ||
          tolower(header) %in% tolower(names(fields))) {
        stop("Invalid or duplicate x-mcp-header")
      }
      fields[[header]] <<- list(path = path, type = node$type)
    }
    for (i in seq_along(node)) {
      if (identical(names(node)[i], "properties")) {
        for (prop in names(node[[i]])) walk(node[[i]][[prop]], c(path, prop), allowed)
      } else if (is.list(node[[i]])) walk(node[[i]], path, FALSE)
    }
  }
  walk(schema, character(), TRUE)
  fields
}

mcp_header_value <- function(x) {
  if (mcp_string(x)) {
    if (grepl("[^\\x20-\\x7E\\t]|^[ \\t]|[ \\t]$", x, perl = TRUE) ||
        (startsWith(x, "=?base64?") && endsWith(x, "?="))) {
      return(paste0("=?base64?", openssl::base64_encode(charToRaw(enc2utf8(x))), "?="))
    }
    return(x)
  }
  if (is.logical(x) && length(x) == 1L && !is.na(x)) return(tolower(as.character(x)))
  if (is.numeric(x) && mcp_id(x) && abs(x) <= 2^53 - 1) return(sprintf("%.0f", x))
  stop("Unsafe MCP header value")
}

mcp_custom_headers <- function(schema, arguments) {
  headers <- list()
  fields <- mcp_header_map(schema)
  for (name in names(fields)) {
    value <- arguments
    for (key in fields[[name]]$path) {
      value <- if (is.list(value)) value[[key]] else NULL
    }
    if (!is.null(value)) headers[[paste0("Mcp-Param-", name)]] <- mcp_header_value(value)
  }
  headers
}

mcp_standard_headers <- function(msg) {
  headers <- list("MCP-Protocol-Version" = msg$params[["_meta"]][[mcp_version_key]],
                  "Mcp-Method" = msg$method)
  value <- switch(msg$method, "tools/call" = , "prompts/get" = msg$params$name,
                  "tasks/get" = , "tasks/update" = , "tasks/cancel" = msg$params$taskId,
                  "resources/read" = msg$params$uri)
  if (!is.null(value)) headers[["Mcp-Name"]] <- mcp_header_value(value)
  headers
}

mcp_headers_match <- function(msg, headers, schema = NULL) {
  tryCatch({
    expected <- c(mcp_standard_headers(msg), mcp_custom_headers(schema, msg$params$arguments))
    for (key in names(expected)) {
      received <- headers[[tolower(key)]]
      if (!mcp_string(received)) return(FALSE)
      if (!identical(received, expected[[key]])) {
        if (startsWith(received, "=?base64?") && endsWith(received, "?=")) {
          if (startsWith(expected[[key]], "=?base64?")) return(FALSE)
          encoded <- substr(received, 10L, nchar(received) - 2L)
          raw <- openssl::base64_decode(encoded)
          if (!identical(as.character(openssl::base64_encode(raw)), encoded)) return(FALSE)
          if (identical(rawToChar(raw), expected[[key]])) next
        }
        return(FALSE)
      }
    }
    TRUE
  }, error = function(e) FALSE)
}
