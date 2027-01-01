# Transport contract: exchange one request, dispatch interleaved messages,
# and expose send() for replies, notifications and cancellation.
mcp_write_line <- function(process, value, deadline) {
  bytes <- charToRaw(enc2utf8(paste0(mcp_serialize(value), "\n")))
  repeat {
    bytes <- process$write_input(bytes)
    if (!length(bytes)) break
    mcp_remaining(deadline)
    if (process$has_error_connection()) process$read_error(n = 8192L)
    Sys.sleep(0.002)
  }
}

mcp_close_process <- function(process) {
  if (is.null(process) || !process$is_alive()) return(invisible(NULL))
  try(close(process$get_input_connection()), silent = TRUE)
  process$wait(300)
  if (process$is_alive()) {
    try(process$signal(15L), silent = TRUE)
    process$wait(300)
  }
  if (process$is_alive()) process$kill()
  invisible(NULL)
}

mcp_stdio <- function(command, args, env, inherit_env, frame_limit = 32 * 1024^2) {
  tr <- new.env(parent = emptyenv())
  tr$type <- "stdio"
  tr$start <- function() {
    tr$frames <- mcp_frames(frame_limit)
    tr$process <- processx::process$new(
      command, args, stdin = "|", stdout = "|", stderr = "|", encoding = "UTF-8",
      env = mcp_build_process_env(env, inherit_env), cleanup = TRUE
    )
  }
  tr$alive <- function() tr$process$is_alive()
  tr$close <- function() mcp_close_process(tr$process)
  tr$send <- function(msg, deadline) mcp_write_line(tr$process, msg, deadline)
  tr$poll <- function(dispatch, deadline) {
    p <- tr$process
    repeat {
      left <- mcp_remaining(deadline)
      # Both pipes can be busy for hours. Diagnostics never debit the
      # response and do not extend the absolute deadline.
      p$read_error(n = 8192L)
      frames <- tr$frames
      chunk <- if (nzchar(frames$tail)) "" else p$read_output(n = 65536L)
      line <- frames$take(chunk)
      if (inherits(line, "mcp_oversize")) {
        msg <- mcp_oversize(line, function(x) tr$send(x, deadline))
        if (!is.null(msg)) return(dispatch(msg))
        next
      }
      if (!is.null(line)) {
        if (!nzchar(trimws(line))) next
        msg <- mcp_deserialize(line)
        if (!mcp_is_object(msg)) stop("Invalid JSON-RPC message on stdout")
        return(dispatch(msg))
      }
      if (nzchar(chunk)) next
      if (!p$is_alive() && !p$is_incomplete_output()) {
        rlang::abort("MCP server closed the connection", class = "mcp_closed")
      }
      p$poll_io(as.integer(min(50, ceiling(left * 1000))))
    }
  }
  tr$exchange <- function(msg, dispatch, deadline, headers) {
    tr$send(msg, deadline)
    repeat {
      reply <- tr$poll(dispatch, deadline)
      if (!is.null(reply)) return(reply)
    }
  }
  tr$cancel <- function(id, reason) {
    tr$send(jsonrpc_request("notifications/cancelled", list(requestId = id, reason = reason)),
            mcp_now() + 1)
  }
  tr$start()
  tr
}


# Do not read stdin() here. In Rscript it refers to the script, not fd 0.
# Keep a nonblocking queue for cancellation and nested legacy requests.
mcp_serve_stdio <- function(server, peer, tasks, input = NULL) {
  if (is.null(input) && .Platform$OS.type != "windows") {
    input <- processx::conn_create_fd(0L, encoding = "UTF-8", close = FALSE)
  } else {
    if (is.null(input)) input <- file("stdin", encoding = "UTF-8")
    if (!isOpen(input)) {
      open(input, "r")
      on.exit(close(input))
    }
  }
  queue <- list()
  replies <- new.env(parent = emptyenv())
  peer$send <- function(msg) {
    if (isTRUE(peer$redirecting)) {
      sink()
      on.exit(sink(peer$output))
    }
    cat(mcp_serialize(msg), "\n", file = stdout(), sep = "")
    flush(stdout())
  }
  read_one <- function(wait) {
    if (inherits(input, "connection")) {
      if (!wait) return(NULL)
      return(readLines(input, n = 1L, warn = FALSE))
    }
    if (processx::poll(list(input), if (wait) 100L else 0L)[[1L]] != "ready") return(NULL)
    line <- processx::conn_read_lines(input, 1L)
    if (!length(line) && processx::conn_is_incomplete(input)) return(NULL)
    line
  }
  peer$poll <- function(wait) {
    line <- read_one(wait)
    if (is.null(line)) return(FALSE)
    if (!length(line)) {
      peer$closed <- TRUE
      return(FALSE)
    }
    if (!nzchar(line)) return(FALSE)
    msg <- mcp_deserialize(line)
    if (mcp_is_object(msg) && identical(msg$method, "notifications/cancelled")) {
      server$process_message(line, peer)
    } else if (mcp_is_object(msg) && is.null(msg$method) && mcp_id(msg$id) &&
               mcp_same_id(msg$id, peer$pending)) {
      replies[[as.character(msg$id)]] <- msg
    } else {
      queue[[length(queue) + 1L]] <<- line
    }
    TRUE
  }
  peer$reverse <- function(req, ctx) {
    id <- mcp_random_id()
    peer$pending <- id
    on.exit(peer$pending <- NULL)
    peer$send(jsonrpc_request(req$method, req$params, id))
    deadline <- mcp_now() + 60
    while (is.null(replies[[id]])) {
      mcp_remaining(deadline)
      peer$poll(TRUE)
      mcp_checkpoint(ctx)
    }
    reply <- replies[[id]]
    rm(list = id, envir = replies)
    mcp_unwrap(reply)
  }
  repeat {
    mcp_tasks_tick(tasks, list(peer))
    if (!length(queue)) {
      if (isTRUE(peer$closed)) break
      peer$poll(TRUE)
      next
    }
    line <- queue[[1L]]
    queue <- queue[-1L]
    response <- mcp_stdio_response(server, peer, line)
    if (!is.null(response)) peer$send(response)
  }
  invisible(NULL)
}

mcp_stdio_response <- function(server, peer, line) {
  # Preserve the printed text item on legacy tool calls. Keep diagnostics
  # off the protocol channel even while a tool is sending a reverse request.
  msg <- mcp_deserialize(line)
  capture <- mcp_is_object(msg) && identical(msg$method, "tools/call") &&
    !is.null(peer$version)
  printed <- character()
  peer$output <- if (capture) textConnection("printed", "w", local = TRUE) else stderr()
  sink(peer$output)
  peer$redirecting <- TRUE
  response <- tryCatch(server$process_message(line, peer), finally = {
    sink()
    peer$redirecting <- FALSE
    if (capture) close(peer$output)
    peer$output <- NULL
  })
  if (capture && any(nzchar(printed)) && !is.null(response$result$content)) {
    extra <- mcp_text(paste0("[printed output]\n", paste(printed, collapse = "\n")))
    response$result$content <- c(response$result$content, list(extra))
  }
  response
}

mcp_random_id <- function() paste0(format(sodium::random(16L)), collapse = "")
