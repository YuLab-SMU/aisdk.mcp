task_rpc <- function(server, method, params, owner = "user", enabled = TRUE) {
  caps <- list(roots = mcp_object())
  if (enabled) caps$extensions[[mcp_tasks_key]] <- mcp_object()
  params[["_meta"]] <- mcp_meta(caps, list(name = "client", version = "1"))
  peer <- mcp_peer()
  peer$principal <- owner
  server$process_message(mcp_serialize(jsonrpc_request(method, params, 1L)), peer)
}

test_that("task support is gated per request before running a required tool", {
  s <- create_mcp_server()
  runs <- 0L
  s$add_tool(function() {
    runs <<- runs + 1L
    mcp_task(function(inputs) length(inputs), input_requests = list(
      first = list(method = "roots/list"), second = list(method = "roots/list")))
  }, "two", task_support = "required")
  s$add_tool(function() mcp_task(function() "sync"), "optional", task_support = "optional")
  rejected <- task_rpc(s, "tools/call", list(name = "two"), enabled = FALSE)
  expect_identical(rejected$error$code, -32021L)
  expect_named(rejected$error$data$requiredCapabilities$extensions, mcp_tasks_key)
  expect_identical(runs, 0L)
  sync <- task_rpc(s, "tools/call", list(name = "optional"), enabled = FALSE)
  expect_identical(sync$result$content[[1L]]$text, "sync")
  task <- task_rpc(s, "tools/call", list(name = "two"))$result
  expect_identical(task$resultType, "task")
  expect_identical(task$status, "input_required")
  expect_null(task$inputRequests)
  expect_null(task$requestState)
  params <- list(taskId = task$taskId)
  for (method in c("tasks/get", "tasks/update", "tasks/cancel")) {
    expect_identical(task_rpc(s, method, params, owner = "other")$error$code, -32602L)
    expect_identical(task_rpc(s, method, params, enabled = FALSE)$error$code, -32021L)
  }
  first <- list(roots = list())
  update <- function(...) task_rpc(s, "tasks/update", c(params, list(inputResponses = list(...))))
  expect_identical(update(first = first, second = list(roots = 12L))$error$code, -32602L)
  get <- function() task_rpc(s, "tasks/get", params)$result
  expect_named(get()$inputRequests, c("first", "second"))
  expect_identical(update(first = first)$result$resultType, "complete")
  expect_named(get()$inputRequests, "second")
  expect_null(update(first = first, unknown = first)$error)
  expect_named(get()$inputRequests, "second")
  for (i in 1:2) expect_null(task_rpc(s, "tasks/cancel", params)$error)
  expect_identical(get()$status, "cancelled")
  expect_null(get()$inputRequests)
  expect_identical(task_rpc(s, "tasks/list", params)$error$code, -32601L)
})

test_that("embedded tasks expire and protect subscription filters", {
  s <- create_mcp_server()
  s$add_tool(function() mcp_task(function(inputs) TRUE, ttl_ms = 20L,
    input_requests = list(roots = list(method = "roots/list"))), "short", task_support = "required")
  handle <- task_rpc(s, "tools/call", list(name = "short"))$result
  expect_true(mcp_nonempty(handle$taskId))
  filter <- list(notifications = list(taskIds = list(handle$taskId)))
  expect_identical(task_rpc(s, "subscriptions/listen", filter, enabled = FALSE)$error$code, -32021L)
  Sys.sleep(0.04)
  expect_identical(task_rpc(s, "tasks/get", list(taskId = handle$taskId))$error$code, -32602L)
  expect_error(mcp_task(identity, ttl_ms = 0))
  expect_error(mcp_task(identity, poll_ms = 0.5))
})

test_that("background task results are usable through client polling", {
  s <- create_mcp_server()
  s$add_tool(function() mcp_task(function(x) paste("got", x), list(42), poll_ms = 30),
             "work", task_support = "required")
  s$add_tool(function() mcp_task(function() stop("private details"), poll_ms = 25),
             "failure", task_support = "required")
  s$add_tool(function() mcp_task(function() list(isError = TRUE,
    content = list(list(type = "text", text = "refused"))), poll_ms = 25),
    "refuse", task_support = "required")
  cl <- loopback_client(function(msg, dispatch) s$process_message(mcp_serialize(msg)))
  on.exit(cl$close())
  handle <- cl$start_task("work")
  expect_identical(handle$status, "working")
  expect_identical(cl$wait_task(handle$taskId, 15)$content[[1L]]$text, "got 42")
  expect_identical(cl$get_task(handle$taskId)$status, "completed")
  expect_null(cl$cancel_task(handle$taskId)$error)
  expect_identical(cl$get_task(handle$taskId)$status, "completed")
  expect_error(cl$call_tool("refuse"), "refused", class = "mcp_tool_error")
  expect_true(cl$call_tool("refuse", error_on_failure = FALSE)$isError)
  expect_error(cl$call_tool("failure"), "Task worker failed", class = "mcp_rpc_error")
})

test_that("skills are lazy, paginated and verified per file", {
  s <- create_mcp_server(page_size = 1L)
  manifest <- "---\nname: example\ndescription: Test\n---\nHello \u03b1\n"
  files <- list("SKILL.md" = manifest, "references/guide.md" = "Guide", "binary" = as.raw(0:3))
  s$add_skill(files, "a")
  s$add_skill(files, "b")
  reads <- character()
  cl <- loopback_client(function(msg, dispatch) {
    if (msg$method == "resources/read") reads <<- c(reads, msg$params$uri)
    s$process_message(mcp_serialize(msg))
  })
  on.exit(cl$close())
  entries <- cl$list_skills()
  expect_length(entries, 2L)
  entry <- cl$get_skill("skill://a/example/SKILL.md")
  expect_identical(entries[[1]], entry)
  expect_length(cl$read_directory("skill://a/example"), 3L)
  expect_identical(cl$read_directory("skill://a/example/references")[[1L]]$name, "guide.md")
  expect_length(reads, 0L)
  expect_error(cl$read_skill(entry, "skill://a/example/unlisted"), "Unlisted")
  expect_error(cl$read_skill(entry, "skill://b/example/SKILL.md"), "Invalid")
  expect_length(reads, 0L)
  expect_identical(cl$read_skill(entry), manifest)
  expect_length(reads, 1L)
  expect_identical(cl$read_skill(entry, "skill://a/example/binary"), as.raw(0:3))
  expect_error(cl$read_directory(entry$uri), class = "mcp_rpc_error")
  expect_error(cl$get_skill("skill://none/SKILL.md"), class = "mcp_rpc_error")
  entry$frontmatter$description <- "Other"
  expect_error(cl$read_skill(entry), "frontmatter mismatch")
  entry <- entries[[1]]
  entry$resources[[1]]$size <- 10L
  expect_error(cl$read_skill(entry), "size mismatch")
  entry <- entries[[1]]
  entry$resources[[1]]$digest <- mcp_skill_digest(as.raw(1:3))
  expect_error(cl$read_skill(entry), "digest mismatch")
  entry$resources <- "dynamic"
  expect_error(cl$read_skill(entry), "no verifiable")
  expect_identical(cl$read_skill(entry, allow_dynamic = TRUE), manifest)
  expect_error(s$add_skill(files, "a"), "conflicts")
})

test_that("skill file paths, sizes and frontmatter are restricted", {
  for (bad in c("../x", "/x", ".", "a/..", "a//x", "a\\x", "%2e%2e/x", "a?x", "a#x")) {
    expect_false(mcp_skill_path(bad))
  }
  expect_error(mcp_skill_frontmatter("---\nname: !expr stop()\n---"), "Unsupported")
  expect_error(mcp_skill_frontmatter("no metadata"), "frontmatter")
  expect_error(mcp_skill_files(list("SKILL.md" =
    "---\nname: test\ndescription: text\nmetadata:\n  io.modelcontextprotocol/key: value\n---"),
    NULL), "reserved")
  entry <- mcp_skill_files(list("SKILL.md" = "---\nname: test\ndescription: text\n---"), NULL)$entry
  entry$resources[[1L]]$size <- 17 * 1024^2
  expect_error(mcp_skill_check(entry), "oversized")
  entry$resources <- rep(entry$resources, 513L)
  expect_error(mcp_skill_check(entry), "count")
  expect_true(mcp_skill_compare(list(a = "a", b = 2), list(b = 2L, a = "a")))
  expect_false(mcp_skill_compare(list(a = 1), list(a = "1")))
})
