mcp_http_url <- function(url, secure = FALSE) {
  if (!mcp_nonempty(url) || grepl("[[:cntrl:]\\\\]", url)) stop("Invalid HTTP URL")
  parsed <- httr2::url_parse(url)
  if (!isTRUE(parsed$scheme %in% c("http", "https")) || !mcp_nonempty(parsed$hostname) ||
      !is.null(parsed$username) || !is.null(parsed$password) || !is.null(parsed$fragment)) {
    stop("An absolute HTTP(S) URL without credentials or fragment is required")
  }
  if (secure && parsed$scheme != "https" &&
      !tolower(parsed$hostname) %in% c("localhost", "127.0.0.1", "::1", "[::1]")) {
    stop("OAuth requires HTTPS outside loopback")
  }
  parsed
}

mcp_origin <- function(url) {
  u <- mcp_http_url(url)
  port <- u$port %||% if (u$scheme == "https") 443 else 80
  paste0(u$scheme, "://", tolower(u$hostname), ":", port)
}

mcp_http_request <- function(url) {
  httr2::request(url) |>
    httr2::req_options(followlocation = FALSE) |>
    httr2::req_error(is_error = function(resp) FALSE)
}

mcp_next_event <- function(stream, deadline) {
  repeat {
    line <- mcp_stream_line(stream, deadline)
    if (is.null(line)) return(NULL)
    if (!nzchar(line)) {
      event <- list(type = stream$event, data = paste(stream$data, collapse = "\n"))
      stream$event <- "message"
      stream$size <- 0L
      stream$data <- character()
      if (nzchar(event$data)) return(event)
      next
    }
    if (startsWith(line, ":")) next
    field <- sub(":.*", "", line)
    value <- if (grepl(":", line, fixed = TRUE)) sub("^[^:]*: ?", "", line) else ""
    if (field == "data") {
      stream$size <- stream$size + nchar(value, type = "bytes") + 1
      if (stream$size > 64 * 1024^2) stop("MCP event too large")
      stream$data <- c(stream$data, value)
    } else if (field == "event") stream$event <- value
    else if (field == "id") stream$id <- value
    else if (field == "retry" && grepl("^[0-9]+$", value)) stream$retry <- as.numeric(value) / 1000
  }
}

mcp_http <- function(url, headers, oauth, timeout, legacy = FALSE) {
  mcp_http_url(url, secure = !is.null(oauth))
  mcp_check_timeout(timeout)
  headers <- mcp_object(headers)
  mcp_validate_headers(headers)
  if (any(grepl("^(mcp-|accept$|host$|content-|connection$|transfer-encoding$)",
                names(headers), ignore.case = TRUE))) stop("Reserved MCP transport header")
  if (!is.null(oauth) && (!inherits(oauth, "mcp_oauth") ||
      any(tolower(names(headers)) %in% c("authorization", "dpop")))) stop("Invalid or conflicting OAuth configuration")
  tr <- new.env(parent = emptyenv())
  tr$type <- if (legacy) "sse" else "http"
  tr$endpoint <- url
  tr$streams <- list()
  tr$closed <- FALSE
  tr$alive <- function() !tr$closed
  pool <- curl::new_pool(host_con = 64L)
  perform <- function(method, deadline, message = NULL, extra = list(), persistent = FALSE,
                      pump = NULL) {
    target <- if (legacy && method == "GET") url else tr$endpoint
    body <- NULL
    h <- c(headers, extra)
    h$Accept <- if (method == "GET") "text/event-stream" else "application/json, text/event-stream"
    if (!legacy && !is.null(tr$version)) h[["MCP-Protocol-Version"]] <- tr$version
    if (!legacy && !is.null(tr$session)) h[["Mcp-Session-Id"]] <- tr$session
    if (!is.null(message)) {
      if (identical(message$params[["_meta"]][[mcp_version_key]], mcp_modern)) {
        h <- c(h, mcp_standard_headers(message))
      } else if (!legacy && !is.null(message$method)) {
        # Streamable HTTP gateways can route older handshakes by method too.
        h[["Mcp-Method"]] <- mcp_header_value(message$method)
      }
      body <- charToRaw(enc2utf8(mcp_serialize(message)))
      h[["Content-Type"]] <- "application/json"
    }
    tries <- 0L
    nonce_retry <- FALSE
    repeat {
      auth <- if (!is.null(oauth)) oauth$authorization(url, method, target)
      resp <- mcp_http_open(pool, target, method, c(h, auth), body, deadline, persistent, pump)
      status <- resp$status
      nonce <- resp$headers[["dpop-nonce"]]
      if (!is.null(auth$DPoP)) oauth$save_nonce(url, nonce)
      if (status == 401L && !is.null(auth$DPoP) &&
          identical(mcp_challenge_param(resp$headers[["www-authenticate"]], "error"),
                    "use_dpop_nonce")) {
        mcp_http_close(resp)
        if (nonce_retry || !mcp_nonempty(nonce)) stop("Invalid or repeated DPoP nonce challenge")
        nonce_retry <- TRUE
        next
      }
      if (!status %in% c(401L, 403L) || is.null(oauth) || tries >= 2L ||
          method == "DELETE") break
      challenge <- resp$headers[["www-authenticate"]]
      mcp_http_close(resp)
      if (status == 403L && !identical(mcp_challenge_param(challenge, "error"), "insufficient_scope")) {
        stop("MCP HTTP status 403")
      }
      oauth$challenge(url, challenge, tr$version %||% message$params$protocolVersion)
      tries <- tries + 1L
    }
    if (status == 404L && !is.null(tr$session)) {
      mcp_http_close(resp)
      rlang::abort("MCP session expired (HTTP 404). Reconnect to initialize a new session.",
                   class = "mcp_session_expired")
    }
    if (status %in% c(401L, 403L) || status >= 500L || (status >= 300L && status < 400L)) {
      mcp_http_close(resp)
      rlang::abort(paste("MCP HTTP status", status), class = "mcp_transport_error")
    }
    resp
  }
  close_stream <- function(key) {
    stream <- tr$streams[[key]]
    if (!is.null(stream)) try(mcp_http_close(stream$response), silent = TRUE)
    tr$streams[[key]] <- NULL
  }
  tr$close <- function() {
    if (tr$closed) return(invisible(NULL))
    tr$closed <- TRUE
    for (key in names(tr$streams)) close_stream(key)
    if (!is.null(tr$session)) try(mcp_http_close(perform("DELETE", mcp_now() + 2)), silent = TRUE)
    invisible(NULL)
  }
  tr$listen <- function() {
    if (!is.null(tr$streams$events)) return(invisible(NULL))
    deadline <- mcp_now() + timeout
    resp <- perform("GET", deadline, persistent = TRUE)
    if (resp$status != 200L ||
        !identical(resp$type, "text/event-stream")) {
      mcp_http_close(resp)
      if (legacy) stop("Server did not open an SSE stream")
      return(invisible(NULL))
    }
    stream <- mcp_stream(resp)
    tr$streams$events <- stream
    if (legacy) {
      event <- mcp_next_event(stream, deadline)
      if (!identical(event$type, "endpoint")) stop("Expected an SSE endpoint event")
      endpoint <- httr2::url_modify_relative(url, event$data)
      if (!identical(mcp_origin(endpoint), mcp_origin(url))) stop("Cross-origin SSE endpoint rejected")
      tr$endpoint <- endpoint
    }
    invisible(NULL)
  }
  tr$poll <- function(dispatch, deadline) {
    if (!length(tr$streams)) stop("No active event stream")
    repeat {
      for (stream in tr$streams) {
        event <- tryCatch(mcp_next_event(stream, min(mcp_now() + 0.05, deadline)),
                          mcp_timeout = function(e) FALSE)
        if (is.null(event)) stop("MCP event stream closed")
        if (!isFALSE(event)) return(dispatch(mcp_deserialize(event$data)))
      }
      mcp_remaining(deadline)
    }
  }
  tr$send <- function(msg, deadline) {
    resp <- perform("POST", deadline, msg)
    on.exit(mcp_http_close(resp))
    if (resp$status >= 400L) stop("MCP HTTP status ", resp$status)
    invisible(NULL)
  }
  tr$cancel <- function(id, reason) {
    close_stream(as.character(id))
    if (!is.null(tr$version)) {
      tr$send(jsonrpc_request("notifications/cancelled", list(requestId = id, reason = reason)),
              mcp_now() + 1)
    }
  }
  tr$exchange <- function(msg, dispatch, deadline, headers) {
    if (legacy) {
      tr$send(msg, deadline)
      repeat {
        reply <- tr$poll(dispatch, deadline)
        if (!is.null(reply)) return(reply)
      }
    }
    listening <- msg$method == "subscriptions/listen"
    pump <- if (!is.null(tr$streams$events)) function() {
      tryCatch(tr$poll(dispatch, min(mcp_now() + 0.01, deadline)),
               mcp_timeout = function(e) NULL)
    }
    resp <- perform("POST", deadline, msg, headers, persistent = listening, pump = pump)
    keep <- FALSE
    on.exit(if (!keep) try(mcp_http_close(resp), silent = TRUE))
    status <- resp$status
    if (msg$method == "initialize" && status == 200L) {
      id <- resp$headers[["mcp-session-id"]]
      if (!is.null(id) && !grepl("^[!-~]+$", id)) stop("Invalid MCP session id")
      tr$session <- id
    }
    if (status >= 400L || !identical(resp$type, "text/event-stream")) {
      body <- mcp_http_body(resp, deadline)
      frame <- mcp_deserialize(body)
      if (status >= 400L && msg$method == "server/discover" &&
          status %in% c(400L, 404L, 405L) &&
          (!mcp_is_object(frame) || !isTRUE(frame$error$code %in% c(-32020L, -32021L, -32022L)))) {
        return(jsonrpc_error(-32601L, "Legacy MCP endpoint", msg$id))
      }
      if (!mcp_is_object(frame)) stop("Invalid MCP HTTP response (", status, ")")
      if (status >= 400L && is.null(frame$error)) rlang::abort(paste("MCP HTTP status", status), class = "mcp_transport_error")
      if (status >= 400L && !is.null(frame$error) && is.null(frame$id)) return(frame)
      reply <- dispatch(frame)
      if (is.null(reply)) stop("Missing or mismatched MCP response id")
      return(reply)
    }
    stream <- mcp_stream(resp)
    resumes <- 0L
    repeat {
      if (is.null(tr$streams$events)) {
        event <- mcp_next_event(stream, deadline)
      } else {
        # The stateful HTTP transport can deliver reverse requests to an
        # independent GET even while the POST is waiting for its result.
        event <- tryCatch(mcp_next_event(stream, min(mcp_now() + 0.025, deadline)),
                          mcp_timeout = function(e) FALSE)
        if (isFALSE(event)) {
          mcp_remaining(deadline)
          tryCatch(tr$poll(dispatch, min(mcp_now() + 0.025, deadline)),
                   mcp_timeout = function(e) NULL)
          next
        }
      }
      if (is.null(event)) {
        if (is.null(tr$version) || !mcp_nonempty(stream$id) || resumes >= 3L) {
          stop("MCP response stream closed without a result")
        }
        resumes <- resumes + 1L
        mcp_http_close(resp)
        Sys.sleep(min(stream$retry, mcp_remaining(deadline)))
        resp <- perform("GET", deadline, extra = list("Last-Event-ID" = stream$id))
        stream <- mcp_stream(resp)
        next
      }
      reply <- dispatch(mcp_deserialize(event$data))
      if (!is.null(reply)) {
        if (listening) {
          tr$streams[[as.character(msg$id)]] <- stream
          keep <- TRUE
        }
        return(reply)
      }
    }
  }
  if (legacy) {
    tryCatch(tr$listen(), error = function(e) {
      tr$close()
      stop(e)
    })
  }
  tr
}
