library(aisdk.mcp)
verify <- function(client, python = TRUE) {
  on.exit(client$close())
  tools <- client$list_tools()
  stopifnot(length(tools) >= 2, client$call_tool("noop")$content[[1L]]$text == "pong")
  if (python) {
    stopifnot(client$call_tool("add", list(a = 2L, b = 3L))$structuredContent$result == 5,
              client$read_resource("data://local/info")$contents[[1L]]$text == "resource",
              client$get_prompt("greet", list(name = "R"))$messages[[1L]]$content$text == "Hello R",
              isTRUE(client$call_tool("fail", list(text = "test"), error_on_failure = FALSE)$isError))
    fail <- Filter(function(t) t$name == "fail", client$as_sdk_tools())[[1L]]
    error <- tryCatch(fail$run(list(text = "test")), mcp_tool_error = identity)
    stopifnot(inherits(error, "mcp_tool_error"), error$result$isError)
  } else {
    stopifnot(client$call_tool("greet", list(name = "R"))$content[[1L]]$text == "Hello R")
  }
}

python <- Sys.which("python3")
verify(create_mcp_client(python, c("-u", "python_server.py")))
verify(create_mcp_client(Sys.which("node"), "ts_server.mjs"), FALSE)
cat("PASS R client -> Python and TypeScript (stdio)\n")

for (lang in c("Python", "TypeScript")) for (mode in c("json", "stream", "sse")) local({
  if (lang == "TypeScript" && mode == "sse") return(invisible(NULL))
  port <- httpuv::randomPort()
  is_python <- lang == "Python"
  command <- if (is_python) python else Sys.which("node")
  script <- if (is_python) "python_server.py" else "ts_server.mjs"
  proc <- processx::process$new(command, c(script, mode, as.character(port)),
                                stderr = "|", stdout = "|")
  on.exit(if (proc$is_alive()) proc$kill())
  for (i in seq_len(100L)) {
    if (!proc$is_alive()) stop(proc$read_error())
    if (any(grepl("Uvicorn running|Ready", proc$read_error_lines()))) break
    proc$poll_io(100)
  }
  base <- paste0("http://127.0.0.1:", port)
  cl <- if (mode == "sse") create_mcp_sse_client(paste0(base, "/sse"), timeout = 10) else
    create_mcp_http_client(paste0(base, "/mcp"), timeout = 10)
  verify(cl, is_python)
  cat("PASS R client ->", lang, "HTTP", mode, "\n")
})

url <- commandArgs(TRUE)[1L]
for (version in c("auto", "2025-11-25")) local({
  received <- character()
  cl <- create_mcp_http_client(url, protocol_version = version, timeout = 8,
    elicitation_handler = function(p) list(action = "accept", content = list(name = "Ada")),
    on_notification = function(n) received <<- c(received, n$method),
    on_progress = function(p) stopifnot(p$total == 2))
  on.exit(cl$close())
  stopifnot(length(cl$list_tools()) == 4, cl$call_tool("ask")$content[[1]]$text == "Ada")
  sub <- cl$subscribe("test://static")
  cl$call_tool("update")
  # A concurrent legacy GET may dispatch the event before call_tool returns.
  if (!"notifications/resources/updated" %in% received) stopifnot(cl$poll(2))
  stopifnot(sum(received == "notifications/resources/updated") == 1,
            sum(received == "notifications/progress") == 2)
  cl$unsubscribe(if (version == "auto") sub else "test://static")
  cat("PASS R client -> R HTTP", cl$protocol_version, "\n")
})
