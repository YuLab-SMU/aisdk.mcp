mcp_run_tool <- function(server, p, ctx, tasks, modes) {
  mcp_require(mcp_nonempty(p[["name"]]), "Missing tool name")
  tool <- server$tools[[p$name]]
  if (is.null(tool)) mcp_invalid(paste("Unknown tool:", p$name))
  args <- p[["arguments"]] %||% mcp_object()
  mcp_require(mcp_is_object(args), "Expected object arguments")
  def <- server$definitions[[p$name]]
  mode <- modes[[p$name]] %||% "forbidden"
  if (mode == "required") mcp_need_extension(ctx, mcp_tasks_key)
  tryCatch({
    mcp_validate(args, def$inputSchema)
    value <- tool$run(args)
    if (inherits(value, "mcp_task_plan")) {
      if (mode == "forbidden") mcp_fail(-32603L, "Task support not enabled for tool")
      if (mcp_has_extension(ctx, mcp_tasks_key)) {
        return(mcp_task_create(tasks, value, ctx, def$outputSchema))
      }
      inputs <- if (length(value$requests)) server$request_input(value$requests)
      value$args$inputs <- inputs
      value <- do.call(value$fn, value$args)
    }
    mcp_tool_result(value, def$outputSchema)
  }, error = function(e) {
    if (inherits(e, c("mcp_rpc_error", "mcp_input_required", "mcp_cancelled"))) stop(e)
    if (inherits(e, "mcp_tool_error")) return(e$result)
    mcp_error_result(conditionMessage(e))
  })
}

mcp_read_resource <- function(server, uri, modern) {
  mcp_require(mcp_nonempty(uri), "Missing resource URI")
  resource <- server$resources[[uri]]
  if (!is.null(resource)) {
    return(mcp_resource_contents(uri, resource$mimeType, resource$read_fn()))
  }
  for (template in server$templates) {
    args <- mcp_template_match(template$uriTemplate, uri)
    if (is.null(args)) next
    if (startsWith(uri, "file:") && any(vapply(args, function(x) {
      x %in% c(".", "..") || grepl("[/\\\\]", x)
    }, logical(1)))) mcp_invalid("Invalid file path variable")
    return(mcp_resource_contents(uri, template$mimeType, template$read_fn(args)))
  }
  mcp_fail(if (modern) -32602L else -32002L, "Resource not found", list(uri = uri))
}

mcp_render_prompt <- function(server, p) {
  mcp_require(mcp_nonempty(p[["name"]]), "Missing prompt name")
  prompt <- server$prompts[[p$name]]
  if (is.null(prompt)) mcp_invalid(paste("Unknown prompt:", p$name))
  args <- p$arguments %||% mcp_object()
  mcp_require(mcp_is_object(args) && all(vapply(args, mcp_string, logical(1))),
              "Expected string prompt arguments")
  for (arg in prompt$arguments) {
    if (isTRUE(arg$required) && is.null(args[[arg$name]])) {
      mcp_invalid(paste("Missing prompt argument", arg$name))
    }
  }
  messages <- prompt$render(args)
  if (mcp_string(messages)) messages <- list(list(role = "user", content = mcp_text(messages)))
  list(description = prompt$description, messages = unname(messages))
}

mcp_subscribe <- function(ctx) {
  peer <- ctx$peer
  p <- ctx$params
  if (ctx$modern && ctx$msg$method == "subscriptions/listen") {
    mcp_require(mcp_is_object(p$notifications), "Missing subscriptions filter")
    if (!is.null(p$notifications$taskIds)) {
      mcp_need_extension(ctx, mcp_tasks_key)
      ids <- p$notifications$taskIds
      mcp_require(mcp_array(ids) && all(vapply(ids, mcp_nonempty, logical(1))), "Invalid taskIds")
    }
    id <- ctx$msg$id
    peer$subscriptions[[as.character(id)]] <- list(id = id, send = ctx$send,
                                                   filter = p$notifications)
    meta <- stats::setNames(list(id), mcp_subscription_key)
    ctx$send(jsonrpc_request("notifications/subscriptions/acknowledged",
                             list(notifications = p$notifications, `_meta` = meta)))
    peer$stream <- TRUE
    return(NULL)
  }
  if (ctx$modern || ctx$msg$method == "subscriptions/listen") {
    mcp_fail(-32601L, "Unsupported subscription method")
  }
  mcp_require(mcp_nonempty(p$uri), "Missing subscription URI")
  old <- unlist(peer$subscriptions$legacy$filter$resourceSubscriptions)
  uris <- if (ctx$msg$method == "resources/subscribe") union(old, p$uri) else setdiff(old, p$uri)
  peer$subscriptions$legacy$filter$resourceSubscriptions <- uris
  mcp_object()
}
