# Each stdio process or legacy HTTP session has a peer. Stateless requests
# receive a fresh peer. Only transport subscriptions outlive such a request.
mcp_peer <- function(strict = TRUE) {
  peer <- new.env(parent = emptyenv())
  peer$strict <- strict
  peer$ready <- FALSE
  peer$caps <- mcp_object()
  peer$level <- "info"
  peer$subscriptions <- list()
  peer$send <- function(msg) invisible(NULL)
  peer$poll <- function(wait) FALSE
  peer
}

mcp_context <- function(peer, msg) {
  ctx <- new.env(parent = emptyenv())
  ctx$peer <- peer
  ctx$msg <- msg
  ctx$params <- msg$params %||% mcp_object()
  ctx$meta <- ctx$params[["_meta"]] %||% mcp_object()
  ctx$version <- ctx$meta[[mcp_version_key]]
  ctx$modern <- !is.null(ctx$version)
  ctx$caps <- if (ctx$modern) ctx$meta[[mcp_caps_key]] else peer$caps
  ctx$cancelled <- FALSE
  ctx$round <- 0L
  ctx$answers <- list()
  ctx$send <- peer$send
  ctx
}

mcp_checkpoint <- function(ctx) {
  if (is.null(ctx)) stop("No request in progress")
  ctx$peer$poll(FALSE)
  if (ctx$cancelled || isTRUE(ctx$peer$closed)) {
    rlang::abort("Request cancelled", class = "mcp_cancelled")
  }
  invisible(NULL)
}

mcp_server_progress <- function(ctx, progress, total, message) {
  mcp_checkpoint(ctx)
  token <- ctx$meta$progressToken
  if (is.null(token)) return(invisible(FALSE))
  if (!is.numeric(progress) || length(progress) != 1L || !is.finite(progress) ||
      (!is.null(ctx$last_progress) && progress <= ctx$last_progress)) {
    stop("Progress must increase")
  }
  ctx$last_progress <- progress
  params <- list(progressToken = token, progress = progress)
  params$total <- total
  params$message <- message
  ctx$send(jsonrpc_request("notifications/progress", params))
  invisible(TRUE)
}

mcp_server_log <- function(ctx, level, data, logger) {
  threshold <- if (ctx$modern) ctx$meta[[mcp_level_key]] else ctx$peer$level
  if (is.null(threshold) || !threshold %in% mcp_levels ||
      match(level, mcp_levels) < match(threshold, mcp_levels)) return(invisible(FALSE))
  params <- list(level = level, data = data)
  params$logger <- logger
  ctx$send(jsonrpc_request("notifications/message", params))
  invisible(TRUE)
}

# Bind an opaque continuation to the original operation and its authorized
# principal. Never unserialize user-controlled R objects.
mcp_state_binding <- function(ctx) {
  p <- ctx$params
  list(method = ctx$msg$method, name = p$name, uri = p$uri, arguments = p$arguments,
       principal = ctx$peer$principal)
}

mcp_seal <- function(ctx, key) {
  contents <- list(binding = mcp_state_binding(ctx), answers = ctx$answers,
                   expires = as.numeric(Sys.time()) + 600)
  bytes <- sodium::data_encrypt(charToRaw(enc2utf8(mcp_serialize(contents))), key)
  as.character(openssl::base64_encode(c(attr(bytes, "nonce"), bytes)))
}

mcp_open_state <- function(ctx, key) {
  token <- ctx$params$requestState
  if (is.null(token)) return(list())
  state <- tryCatch({
    if (!mcp_string(token) || nchar(token) > 4194304L) stop("Invalid state")
    bytes <- openssl::base64_decode(token)
    if (!identical(as.character(openssl::base64_encode(bytes)), token)) stop("Invalid state")
    raw <- sodium::data_decrypt(bytes[-seq_len(24L)], key, bytes[seq_len(24L)])
    mcp_deserialize(rawToChar(raw))
  }, error = function(e) NULL)
  if (is.null(state) || state$expires < as.numeric(Sys.time()) ||
      !identical(mcp_serialize(state$binding), mcp_serialize(mcp_state_binding(ctx)))) {
    mcp_invalid("Invalid or expired requestState")
  }
  state$answers
}

mcp_check_answer <- function(request, answer) {
  if (!mcp_is_object(answer)) return(FALSE)
  switch(request$method,
    "elicitation/create" = {
      if (!mcp_string(answer$action) || !answer$action %in% c("accept", "decline", "cancel")) {
        return(FALSE)
      }
      schema <- request$params$requestedSchema
      if (answer$action == "accept" && !is.null(schema)) {
        return(tryCatch({
          mcp_validate(answer$content, schema)
          TRUE
        }, error = function(e) FALSE))
      }
      TRUE
    },
    "sampling/createMessage" = mcp_string(answer$model) &&
      isTRUE(answer$role %in% c("assistant", "user")) && is.list(answer$content),
    "roots/list" = mcp_array(answer$roots),
    FALSE
  )
}

mcp_validate_requests <- function(ctx, requests) {
  requests <- mcp_object(requests)
  for (req in requests) {
    cap <- switch(req$method, "sampling/createMessage" = "sampling",
                  "roots/list" = "roots", "elicitation/create" = "elicitation",
                  mcp_invalid("Unknown input method"))
    if (!mcp_is_object(ctx$caps[[cap]])) {
      mcp_fail(-32021L, paste("Missing client capability", cap),
               list(requiredCapabilities = stats::setNames(list(mcp_object()), cap)))
    }
  }
  requests
}

mcp_server_input <- function(ctx, requests, key, require_state = TRUE) {
  if (!ctx$msg$method %in% c("tools/call", "resources/read", "prompts/get")) {
    mcp_invalid("This method cannot request input")
  }
  requests <- mcp_validate_requests(ctx, requests)
  if (!ctx$modern) {
    return(lapply(requests, function(req) {
      answer <- ctx$peer$reverse(req, ctx)
      if (!mcp_check_answer(req, answer)) mcp_invalid("Invalid client input")
      answer
    }))
  }
  ctx$round <- ctx$round + 1L
  if (ctx$round > 16L) mcp_invalid("Input round limit exceeded")
  if (ctx$round <= length(ctx$answers)) return(ctx$answers[[ctx$round]])
  answers <- if (!is.null(ctx$params$requestState) || identical(require_state, FALSE)) {
    ctx$params$inputResponses
  }
  ctx$params$inputResponses <- NULL
  valid <- mcp_is_object(answers) && all(vapply(names(requests), function(n) {
    mcp_check_answer(requests[[n]], answers[[n]])
  }, logical(1)))
  if (!valid) {
    result <- list(resultType = "input_required", inputRequests = requests,
                   requestState = mcp_seal(ctx, key))
    rlang::abort("Input requested", class = "mcp_input_required", result = result)
  }
  ctx$answers[[ctx$round]] <- answers[names(requests)]
  ctx$answers[[ctx$round]]
}

mcp_page <- function(entries, field, cursor, page_size) {
  entries <- unname(entries)
  start <- 0
  if (!is.null(cursor)) {
    mcp_require(mcp_string(cursor) && grepl("^[0-9]+$", cursor), "Invalid cursor")
    start <- as.numeric(cursor)
    mcp_require(start < length(entries), "Cursor out of range")
  }
  end <- min(length(entries), start + page_size)
  idx <- start + seq_len(end - start)
  result <- stats::setNames(list(entries[idx]), field)
  if (end < length(entries)) result$nextCursor <- as.character(end)
  result
}

mcp_notify_peers <- function(peers, method, uri = NULL) {
  field <- switch(method, "tools" = "toolsListChanged", "prompts" = "promptsListChanged",
                  "resources" = "resourcesListChanged", "updated" = "resourceSubscriptions")
  event <- if (is.null(uri)) paste0("notifications/", method, "/list_changed") else
    "notifications/resources/updated"
  for (peer in as.list(peers)) {
    for (sub in peer$subscriptions) {
      enabled <- if (is.null(uri)) isTRUE(sub$filter[[field]]) else uri %in% sub$filter[[field]]
      if (!enabled) next
      params <- mcp_object()
      params$uri <- uri
      if (!is.null(sub$id)) params[["_meta"]][[mcp_subscription_key]] <- sub$id
      sub$send(jsonrpc_request(event, params))
    }
  }
  invisible(NULL)
}
