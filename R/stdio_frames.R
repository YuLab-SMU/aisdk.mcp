# processx decodes UTF-8 across reads. Keep at most one partial line and
# one read ahead. Merge equal-size blocks so even byte-at-a-time output
# cannot create a list node per byte or force repeated whole-line copies.
mcp_frames <- function(limit = 32 * 1024^2) {
  state <- new.env(parent = emptyenv())
  state$tail <- ""
  state$size <- 0
  state$parts <- list()
  state$header <- ""
  state$take <- function(chunk = "") {
    chunk <- paste0(state$tail, chunk)
    pos <- regexpr("\n", chunk, fixed = TRUE)[1L]
    state$tail <- if (pos < 0L) "" else substring(chunk, pos + 1L)
    part <- if (pos < 0L) chunk else substr(chunk, 1L, pos - 1L)
    n <- nchar(part, type = "bytes")
    if (n > 0 && state$size <= limit) {
      state$size <- state$size + n
      parts <- state$parts
      if (state$size > limit) {
        # Preserve only the beginning of the header. Never look for IDs
        # inside payload text, or retain the body until the next newline.
        state$header <- substr(paste0(c(vapply(parts, substr, "", 1L, 4096L),
                                        substr(part, 1L, 4096L)), collapse = ""), 1L, 4096L)
        state$parts <- list()
      } else {
        k <- length(parts)
        while (k > 0L && nchar(parts[[k]], type = "bytes") <= n) {
          n <- n + nchar(parts[[k]], type = "bytes")
          part <- paste0(parts[[k]], part)
          parts[[k]] <- NULL
          k <- k - 1L
        }
        state$parts <- c(parts, list(part))
      }
    }
    if (pos < 0L) return(NULL)
    line <- if (state$size > limit) structure(state$header, class = "mcp_oversize")
            else paste0(unlist(state$parts, use.names = FALSE), collapse = "")
    state$size <- 0
    state$parts <- list()
    state$header <- ""
    line
  }
  state
}

mcp_oversize <- function(line, send) {
  # Only a complete object prefix before the first payload can establish
  # ownership. In particular a nested, quoted or trailing id cannot.
  at <- regexpr(',[[:space:]]*"(params|result|error)"[[:space:]]*:', line)
  if (at > 0L) {
    header <- tryCatch(mcp_deserialize(paste0(substr(line, 1L, at - 1L), "}")),
                       error = function(e) NULL)
    payload <- sub('^[^"]*"([a-z]+)".*', "\\1", regmatches(line, at))
    if (mcp_is_object(header) && identical(header[["jsonrpc"]], "2.0") &&
        !anyDuplicated(names(header)) && all(names(header) %in% c("method", "id", "jsonrpc"))) {
      id <- header[["id"]]
      method <- header[["method"]]
      if (payload == "params" && mcp_nonempty(method)) {
        if (mcp_id(id)) {
          send(jsonrpc_error(-32600L, "MCP request frame too large", id))
          return(NULL)
        }
        if (!"id" %in% names(header) && startsWith(method, "notifications/")) return(NULL)
      }
      if (payload != "params" && !"method" %in% names(header) && mcp_id(id)) {
        return(jsonrpc_error(-32000L, "MCP response frame too large", id))
      }
    }
  }
  rlang::abort("Cannot attribute oversized MCP frame", class = "mcp_frame_error")
}
