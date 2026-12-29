mcp_tasks_key <- "io.modelcontextprotocol/tasks"

mcp_has_extension <- function(ctx, key) {
  ctx$modern && mcp_is_object(ctx$caps$extensions) && mcp_is_object(ctx$caps$extensions[[key]])
}

mcp_need_extension <- function(ctx, key) {
  if (!mcp_has_extension(ctx, key)) {
    mcp_fail(-32021L, "Missing required client capability",
             list(requiredCapabilities = list(extensions = stats::setNames(list(mcp_object()), key))))
  }
}

#' Describe background work for an MCP tool
#'
#' Return this object from a registered tool. Only the server creates workers.
#' The function runs in a clean R process. Use qualified package functions
#' and pass data explicitly in `args`. Do not capture live connections or the
#' server. A normal return becomes a tool result, including an explicit
#' `list(isError = TRUE, content = ...)`. A worker failure fails the task.
#' With optional support and a client lacking the extension, the operation
#' runs synchronously. Worker processes are not security sandboxes.
#'
#' @param fn R function performing the work.
#' @param args List of serializable arguments to `fn`.
#' @param input_requests Optional named map of MCP input requests. When set,
#'   `fn` receives an additional `inputs` argument with the responses.
#' @param ttl_ms Task lifetime in milliseconds from creation.
#' @param poll_ms Suggested polling interval in milliseconds.
#' @return An execution plan for [McpServer] tools with task support enabled.
#' @export
#' @examples
#' server <- create_mcp_server()
#' server$add_tool(function() mcp_task(function() sum(1:10)), "sum",
#'                 task_support = "optional")
mcp_task <- function(fn, args = list(), input_requests = NULL, ttl_ms = 3600000L, poll_ms = 200L) {
  stopifnot(is.function(fn), is.list(args), mcp_id(ttl_ms), is.numeric(ttl_ms), ttl_ms > 0,
            mcp_id(poll_ms), is.numeric(poll_ms), poll_ms > 0)
  requests <- mcp_object(input_requests)
  if (length(requests) && "inputs" %in% names(args)) stop("Reserved task argument 'inputs'")
  structure(list(fn = fn, args = args, requests = requests, ttl = ttl_ms, poll = poll_ms),
            class = "mcp_task_plan")
}

mcp_task_time <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")

mcp_task_detail <- function(task) {
  value <- task$info
  if (value$status == "input_required") value$inputRequests <- task$pending
  value$result <- task$result
  value$error <- task$error
  value
}

mcp_task_notify <- function(task, peers) {
  for (peer in as.list(peers)) {
    if (!identical(task$owner, peer$principal)) next
    for (sub in peer$subscriptions) {
      if (is.null(sub$id) || !task$info$taskId %in% sub$filter$taskIds) next
      params <- mcp_task_detail(task)
      params[["_meta"]][[mcp_subscription_key]] <- sub$id
      sub$send(jsonrpc_request("notifications/tasks", params))
    }
  }
}

mcp_task_launch <- function(task) {
  args <- task$plan$args
  if (length(task$answers)) args$inputs <- task$answers
  task$worker <- callr::r_bg(function(fn, args) do.call(fn, args),
    args = list(task$plan$fn, args), user_profile = FALSE, system_profile = FALSE,
    supervise = TRUE, stdout = NULL, stderr = NULL)
  task$info$status <- "working"
  task$plan <- NULL
  task$answers <- NULL
}

mcp_task_create <- function(tasks, plan, ctx, schema) {
  if (length(tasks) >= 1024L || sum(vapply(as.list(tasks), function(t) {
    t$info$status %in% c("working", "input_required")
  }, logical(1))) >= 16L) mcp_fail(-32603L, "Task capacity exhausted")
  mcp_validate_requests(ctx, plan$requests)
  task <- new.env(parent = emptyenv())
  task$pending <- plan$requests
  task$plan <- plan
  task$answers <- mcp_object()
  task$owner <- ctx$peer$principal
  task$schema <- schema
  task$expires <- mcp_now() + plan$ttl / 1000
  now <- mcp_task_time()
  id <- mcp_random_id()
  task$info <- list(taskId = id, status = "input_required", createdAt = now,
                    lastUpdatedAt = now, ttlMs = plan$ttl, pollIntervalMs = plan$poll)
  if (!length(plan$requests)) mcp_task_launch(task)
  tasks[[id]] <- task
  c(list(resultType = "task"), task$info)
}

mcp_task_stop <- function(task) {
  if (!is.null(task$worker)) {
    try(task$worker$kill(), silent = TRUE)
    task$worker <- NULL
  }
  task$plan <- task$pending <- task$answers <- NULL
}

mcp_tasks_clear <- function(tasks) {
  for (id in ls(tasks, all.names = TRUE)) {
    mcp_task_stop(tasks[[id]])
    rm(list = id, envir = tasks)
  }
}

mcp_tasks_tick <- function(tasks, peers) {
  if (!length(tasks)) return(invisible(NULL))
  now <- mcp_now()
  for (id in ls(tasks, all.names = TRUE)) {
    task <- tasks[[id]]
    if (now >= task$expires) {
      mcp_task_stop(task)
      rm(list = id, envir = tasks)
      next
    }
    if (is.null(task$worker) || task$worker$is_alive()) next
    result <- tryCatch({
      value <- mcp_tool_result(task$worker$get_result(), task$schema)
      value$resultType <- "complete"
      value
    }, error = function(e) NULL)
    task$worker <- NULL
    if (is.null(result)) {
      task$info$status <- "failed"
      task$error <- list(code = -32603L, message = "Task worker failed")
    } else {
      task$info$status <- "completed"
      task$result <- result
    }
    task$info$lastUpdatedAt <- mcp_task_time()
    mcp_task_notify(task, peers)
  }
}

mcp_task_request <- function(tasks, ctx, peers) {
  mcp_need_extension(ctx, mcp_tasks_key)
  p <- ctx$params
  mcp_require(mcp_nonempty(p$taskId), "Missing taskId")
  task <- tasks[[p$taskId]]
  if (is.null(task) || !identical(task$owner, ctx$peer$principal)) mcp_invalid("Unknown taskId")
  method <- ctx$msg$method
  if (method == "tasks/get") return(mcp_task_detail(task))
  if (method == "tasks/cancel") {
    if (!task$info$status %in% c("working", "input_required")) return(mcp_object())
    mcp_task_stop(task)
    task$info$status <- "cancelled"
  } else {
    mcp_require(mcp_is_object(p$inputResponses), "Missing inputResponses")
    # Ignore duplicate and stale keys. Validate the entire subset atomically.
    keys <- intersect(names(p$inputResponses), names(task$pending))
    if (!length(keys)) return(mcp_object())
    for (key in keys) {
      mcp_require(mcp_check_answer(task$pending[[key]], p$inputResponses[[key]]), "Invalid task input")
    }
    task$answers[keys] <- p$inputResponses[keys]
    task$pending[keys] <- NULL
    if (!length(task$pending)) {
      tryCatch(mcp_task_launch(task), error = function(e) {
        mcp_task_stop(task)
        task$info$status <- "failed"
        task$error <- list(code = -32603L, message = "Could not start task worker")
      })
    }
  }
  task$info$lastUpdatedAt <- mcp_task_time()
  mcp_task_notify(task, peers)
  mcp_object()
}
