# Exercise the subscription stream that the 0.2.0 runner does not yet observe.
library(aisdk.mcp)
url <- commandArgs(TRUE)[1L]
stopifnot(httr2::url_parse(url)$hostname == "127.0.0.1")
events <- list()
cl <- create_mcp_http_client(url, timeout = 10,
  elicitation_handler = function(p) list(action = "accept", content = list(name = "Ada", confirm = TRUE)),
  on_notification = function(n) {
    if (n$method == "notifications/tasks") events[[length(events) + 1L]] <<- n$params
  })
task <- cl$start_task("confirm_delete", list(filename = "sample"))
stopifnot(task$status == "input_required")
sub <- cl$subscribe(notifications = list(taskIds = list(task$taskId)))
invisible(cl$update_task(task$taskId, list(decision = list(action = "accept", content = list(confirm = TRUE)))))
for (i in 1:6) {
  if (any(vapply(events, function(x) x$status == "completed", logical(1)))) break
  cl$poll(1)
}
stopifnot(length(events) >= 2L, events[[1L]]$status == "working",
          events[[2L]]$status == "completed",
          events[[2L]]$result$content[[1L]]$text == "Confirmed sample",
          all(vapply(events, function(n) n$taskId == task$taskId &&
            n[["_meta"]][["io.modelcontextprotocol/subscriptionId"]] == sub, logical(1))))
cl$unsubscribe(sub)
stopifnot(cl$call_tool("multi_input")$content[[1L]]$text == "Received 2",
          cl$call_tool("test_tool_with_task")$content[[1L]]$text == "Hello Ada")
task <- cl$start_task("slow_compute", list(seconds = 30))
invisible(cl$cancel_task(task$taskId))
stopifnot(cl$get_task(task$taskId)$status == "cancelled")
cat("PASS task subscription, input, completion and cancellation over HTTP\n")

entry <- cl$list_skills()[[1L]]
root <- sub("/SKILL.md$", "", entry$uri)
stopifnot(identical(cl$get_skill(entry$uri), entry), length(cl$read_directory(root)) == 3L,
          grepl("Use the reference", cl$read_skill(entry)),
          identical(cl$read_skill(entry, paste0(root, "/data.bin")), as.raw(1:3)))
cl$close()
legacy <- create_mcp_http_client(url, protocol_version = "2025-11-25", timeout = 8)
stopifnot(legacy$call_tool("test_reconnection")$content[[1L]]$text == "Reconnected")
legacy$close()
cat("PASS verified text and binary skills, directory and 2025-11 SSE resumption\n")
