# Each connection has a private request key independent of JSON-RPC ids.
# The framing child never executes application code.
mcp_serve_http <- function(server, peers, host, port, path, origins, authorize,
                           resource_metadata, max_bytes, dpop_url, tasks, poll_tools, require_nonce) {
  stopifnot(is.logical(require_nonce), length(require_nonce) == 1L, !is.na(require_nonce))
  if (require_nonce && is.null(dpop_url)) stop("Nonce challenges require dpop_url")
  nonce <- NULL
  rotate_nonce <- 0
  if (!is.null(dpop_url)) {
    if (is.null(authorize)) stop("DPoP requires a token validator")
    mcp_http_url(dpop_url, secure = TRUE)
    verify <- mcp_dpop_verifier()
  }
  node <- Sys.which("node")
  if (!nzchar(node)) stop("Serving HTTP requires Node.js 18 or newer")
  stopifnot(mcp_nonempty(host), mcp_string(path), startsWith(path, "/"),
            is.numeric(port), port > 0, port <= 65535, max_bytes > 0, is.finite(max_bytes),
            is.null(authorize) || is.function(authorize))
  loopback <- host %in% c("127.0.0.1", "localhost", "::1")
  if (!loopback && is.null(authorize)) stop("Supply authorize before binding outside loopback")
  script <- system.file("transport", "http.cjs", package = "aisdk.mcp", mustWork = TRUE)
  env <- mcp_build_process_env()
  env <- env[names(env) != "NODE_OPTIONS"]
  child <- processx::process$new(node, c(script, host, as.character(port), as.character(max_bytes)),
                                stdin = "|", stdout = "|", stderr = "|", env = env,
                                encoding = "UTF-8", cleanup = TRUE)
  on.exit(mcp_close_process(child))
  queue <- list()
  active <- NULL
  sessions <- new.env(parent = emptyenv())
  # Session ids are capabilities. Bound abandoned state even if a client
  # disappears without DELETE. Open GET streams own a separate channel.
  next_sweep <- 0
  sweep <- function() {
    now <- mcp_now()
    if (now < next_sweep) return()
    next_sweep <<- now + 60
    for (id in ls(sessions, all.names = TRUE)) {
      peer <- sessions[[id]]
      peer$resume <- Filter(function(entry) entry$expires > now, peer$resume)
      if (now - peer$last_seen > 1800 &&
          (is.null(peer$get_key) || is.null(peers[[peer$get_key]]))) rm(list = id, envir = sessions)
    }
  }
  expected <- paste0(c("localhost", "127.0.0.1", "[::1]"), ":", port)
  allowed <- c(origins, if (loopback) paste0("http://", expected))

  send <- function(key, status = 200L, body = "", headers = list(), end = TRUE) {
    mcp_write_line(child, list(key = key, status = status, body = body,
                               headers = mcp_object(headers), end = end), mcp_now() + 30)
    invisible(NULL)
  }
  stream <- function(key, msg = NULL, end = FALSE) {
    headers <- list("Content-Type" = "text/event-stream", "Cache-Control" = "no-cache",
                    "X-Accel-Buffering" = "no")
    body <- if (is.null(msg)) ": open\n\n" else paste0("event: message\ndata: ", mcp_serialize(msg), "\n\n")
    send(key, body = body, headers = headers, end = end)
  }
  stream_sender <- function(key) {
    force(key)
    function(msg) stream(key, msg)
  }
  request_sender <- function(peer, key) {
    force(peer)
    force(key)
    function(frame) {
      peer$stream <- TRUE
      stream(key, frame)
    }
  }
  dispose <- function(key) {
    if (is.null(key)) return()
    peer <- peers[[key]]
    if (!is.null(peer)) {
      peer$closed <- TRUE
      rm(list = key, envir = peers)
    }
    if (identical(key, active$key)) active$closed <- TRUE
  }
  pump <- function(wait) {
    if (!child$is_alive()) stop("HTTP adapter stopped: ", child$read_error())
    line <- child$read_output_lines(n = 1L)
    if (!length(line)) {
      if (wait) child$poll_io(50L)
      return(FALSE)
    }
    item <- mcp_deserialize(line)
    if (!is.null(item$error)) stop(item$error)
    if (!is.null(item$closed)) {
      dispose(item$closed)
    } else if (!is.null(item$ready)) {
      message("MCP HTTP server listening on ", host, ":", item$ready, path)
    } else if (!is.null(item$key)) {
      if (!is.null(active) && item$method == "POST" &&
          !is.null(active$session) &&
          identical(item$headers[["mcp-session-id"]], active$session)) {
        frame <- mcp_deserialize(item$body)
        if (mcp_is_object(frame) && (is.null(frame$method) ||
            identical(frame$method, "notifications/cancelled"))) {
          handle(item)
          return(TRUE)
        }
      }
      queue[[length(queue) + 1L]] <<- item
    }
    TRUE
  }

  handle <- function(req) {
    h <- req$headers
    key <- req$key
    reply <- function(status, result = NULL, headers = list()) {
      if (!is.null(result)) headers[["Content-Type"]] <- "application/json"
      send(key, status, if (is.null(result)) "" else as.character(mcp_serialize(result)), headers)
    }
    if ((loopback && !tolower(h$host %||% "") %in% expected) ||
        (!is.null(h$origin) && !h$origin %in% allowed)) return(reply(403L))
    if (!is.null(resource_metadata) && req$method == "GET" &&
        req$path %in% c("/.well-known/oauth-protected-resource",
                       paste0("/.well-known/oauth-protected-resource", path))) {
      return(reply(200L, resource_metadata))
    }
    if (!identical(req$path, path)) return(reply(404L))
    principal <- NULL
    if (!is.null(authorize)) {
      token <- h$authorization %||% ""
      scheme <- if (is.null(dpop_url)) "Bearer" else "DPoP"
      if (grepl(paste0("^", scheme, " [^ ]+$"), token, ignore.case = TRUE)) {
        principal <- tryCatch({
          access <- sub("^[^ ]+ ", "", token)
          claims <- authorize(access)
          if (scheme == "DPoP") {
            if (!mcp_nonempty(claims$principal)) stop("Missing DPoP principal")
            if (require_nonce && mcp_now() >= rotate_nonce) {
              nonce <<- mcp_random_id()
              rotate_nonce <<- mcp_now() + 60
            }
            verify(h$dpop, dpop_url, req$method, access, claims$jkt, nonce)
            claims$principal
          } else claims
        }, mcp_dpop_nonce = identity, error = function(e) FALSE)
        if (inherits(principal, "mcp_dpop_nonce")) {
          return(reply(401L, headers = list("WWW-Authenticate" = 'DPoP error="use_dpop_nonce"',
                                            "DPoP-Nonce" = nonce, "Cache-Control" = "no-store")))
        }
      }
      if (!isTRUE(principal) && !mcp_nonempty(principal)) {
        challenge <- scheme
        if (!is.null(resource_metadata)) {
          resource <- resource_metadata$resource
          challenge <- paste0(scheme, ' resource_metadata="',
            httr2::url_modify(resource, path = paste0("/.well-known/oauth-protected-resource", path)),
            '"')
        }
        return(reply(401L, headers = list("WWW-Authenticate" = challenge)))
      }
      if (isTRUE(principal)) principal <- as.character(openssl::sha256(charToRaw(token)))
    }
    session <- h[["mcp-session-id"]]
    peer <- if (!is.null(session) && mcp_nonempty(session)) sessions[[session]] else NULL
    if (!is.null(session) && (is.null(peer) || !identical(peer$principal, principal))) {
      return(reply(404L))
    }
    if (!is.null(peer)) peer$last_seen <- mcp_now()
    if (req$method == "DELETE" && !is.null(peer)) {
      if (!is.null(peer$get_key)) {
        send(peer$get_key)
        dispose(peer$get_key)
      }
      rm(list = session, envir = sessions)
      return(reply(204L))
    }
    if (req$method == "GET" && !is.null(peer)) {
      event <- h[["last-event-id"]]
      if (!is.null(event)) {
        if (!mcp_nonempty(event) || is.null(peer$resume[[event]]) ||
            peer$resume[[event]]$expires < mcp_now()) return(reply(404L))
        if (!identical(h[["mcp-protocol-version"]], peer$version)) return(reply(400L))
        result <- peer$resume[[event]]$response
        peer$resume[[event]] <- NULL
        return(stream(key, result, end = TRUE))
      }
      if (!is.null(peer$get_key) && !is.null(peers[[peer$get_key]])) return(reply(409L))
      peer$get_key <- key
      channel <- mcp_peer()
      channel$subscriptions$legacy <- list(filter = peer$subscriptions$legacy$filter,
                                           send = stream_sender(key))
      peers[[key]] <- channel
      return(stream(key))
    }
    if (req$method != "POST") return(reply(405L, headers = list(Allow = "POST")))
    mime <- trimws(tolower(sub(";.*", "", h[["content-type"]] %||% "")))
    if (mime != "application/json") return(reply(415L))
    msg <- mcp_deserialize(req$body)
    if (!mcp_is_object(msg)) return(reply(400L, jsonrpc_error(-32700L, "Parse error")))
    id <- msg[["id"]]
    if (!identical(msg[["jsonrpc"]], "2.0") || ("id" %in% names(msg) && !mcp_id(id))) {
      return(reply(400L, jsonrpc_error(-32600L, "Invalid request")))
    }
    if (!is.null(peer) && is.null(msg$method) && mcp_same_id(id, peer$pending)) {
      if (is.null(msg$result) == is.null(msg$error)) return(reply(400L))
      peer$answer <- msg
      return(reply(202L))
    }
    if (!mcp_nonempty(msg[["method"]])) return(reply(400L, jsonrpc_error(-32600L, "Invalid method", id)))
    if ("params" %in% names(msg) && !mcp_is_object(msg$params)) {
      return(reply(400L, jsonrpc_error(-32602L, "Invalid parameters", id)))
    }
    if (identical(msg$method, "notifications/cancelled") && !is.null(peer)) {
      server$process_message(req$body, peer)
      return(reply(202L))
    }
    version <- h[["mcp-protocol-version"]]
    meta <- if (mcp_is_object(msg$params)) msg$params[["_meta"]] else NULL
    modern <- identical(version, mcp_modern) || (mcp_is_object(meta) && !is.null(meta[[mcp_version_key]])) ||
      identical(msg$method, "server/discover")
    headers <- list()
    if (modern) {
      schema <- if (identical(msg$method, "tools/call") && mcp_string(msg$params$name))
        server$definitions[[msg$params$name]]$inputSchema
      if (!mcp_is_object(meta) || !mcp_string(meta[[mcp_version_key]])) {
        return(reply(400L, jsonrpc_error(-32602L, "Missing MCP request metadata", id)))
      }
      if (!mcp_headers_match(msg, h, schema)) {
        return(reply(400L, jsonrpc_error(-32020L, "MCP header mismatch", id)))
      }
      peer <- mcp_peer()
    } else if (identical(msg$method, "initialize")) {
      if (is.null(id) || !is.null(peer)) return(reply(400L))
      if (length(sessions) >= 512L) return(reply(503L))
      session <- mcp_random_id()
      peer <- mcp_peer()
      peer$session <- session
      headers[["Mcp-Session-Id"]] <- session
    } else if (is.null(peer) || (!is.null(version) && !identical(version, peer$version))) {
      return(reply(400L, jsonrpc_error(-32600L, "Missing session or invalid protocol version", id)))
    }
    active <<- peer
    on.exit({
      active <<- NULL
      # Do not retain the request body or bearer headers in a legacy session.
      if (!modern) {
        peer$reverse <- NULL
        peer$send <- NULL
        peer$answer <- NULL
        peer$subscriptions$legacy$send <- NULL
      }
    })
    peer$principal <- principal
    peer$key <- key
    peer$closed <- FALSE
    peer$poll <- pump
    peer$stream <- FALSE
    peer$send <- request_sender(peer, key)
    peer$reverse <- function(input, ctx) {
      peer$pending <- mcp_random_id()
      peer$answer <- NULL
      on.exit(peer$pending <- NULL)
      peer$send(jsonrpc_request(input$method, input$params, peer$pending))
      deadline <- mcp_now() + 60
      while (is.null(peer$answer)) {
        mcp_remaining(deadline)
        pump(TRUE)
        mcp_checkpoint(ctx)
      }
      mcp_unwrap(peer$answer)
    }
    response <- server$process_message(req$body, peer)
    if (peer$closed) return(invisible(NULL))
    if (identical(msg$method, "initialize") && !modern && is.null(response$error)) {
      peer$last_seen <- mcp_now()
      sessions[[session]] <- peer
    }
    if (identical(msg$method, "subscriptions/listen") && peer$stream && is.null(response)) {
      peer$reverse <- NULL
      peers[[key]] <- peer
      return(invisible(NULL))
    }
    if (!is.null(peer$get_key) && !is.null(peers[[peer$get_key]])) {
      peers[[peer$get_key]]$subscriptions$legacy$filter <- peer$subscriptions$legacy$filter
    }
    if (peer$stream) return(stream(key, response, end = TRUE))
    if (is.null(response)) return(reply(202L))
    # Only completed, non-streaming calls are eligible. Retain one response
    # per event for a bounded time and deliver it to the same session once.
    if (!modern && identical(peer$version, "2025-11-25") &&
        identical(msg$method, "tools/call") && mcp_string(msg$params$name) &&
        msg$params$name %in% poll_tools && length(peer$resume) < 16L &&
        as.numeric(utils::object.size(response)) <= max_bytes) {
      event <- mcp_random_id()
      peer$resume[[event]] <- list(expires = mcp_now() + 60, response = response)
      return(send(key, body = paste0("id: ", event, "\nretry: 100\ndata: \n\n"),
        headers = list("Content-Type" = "text/event-stream", "Cache-Control" = "no-store")))
    }
    status <- if (!modern || is.null(response$error)) 200L else
      if (response$error$code == -32601L) 404L else 400L
    reply(status, response, headers)
  }

  repeat {
    mcp_tasks_tick(tasks, peers)
    if (!length(queue)) {
      pump(TRUE)
      next
    }
    sweep()
    req <- queue[[1L]]
    queue <- queue[-1L]
    tryCatch(handle(req), error = function(e) {
      message("HTTP request failed: ", conditionMessage(e))
      send(req$key, 500L)
    })
    req <- NULL
  }
}
