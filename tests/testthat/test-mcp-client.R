test_that("client correlates IDs, walks opaque cursors and preserves schema extensions", {
  seen <- list()
  client <- loopback_client(function(msg, dispatch) {
    seen[[length(seen) + 1L]] <<- msg
    expect_null(dispatch(jsonrpc_response(list(stale = TRUE), as.character(msg$id))))
    expect_null(dispatch(jsonrpc_response(list(stale = TRUE), msg$id - 1L)))
    if (msg$method == "tools/list") {
      page <- length(seen)
      schema <- list(type = "object", "$defs" = list(t = list(type = "number")))
      result <- list(tools = list(list(name = paste0("tool", page), inputSchema = schema)))
      if (page < 3L) result$nextCursor <- c("", "next + /")[page]
    } else {
      result <- list(content = list(mcp_text("pong")))
    }
    dispatch(jsonrpc_response(result, msg$id))
  })
  tools <- client$list_tools()
  expect_identical(vapply(tools, `[[`, "", "name"), paste0("tool", 1:3))
  expect_identical(tools[[2]]$inputSchema[["$defs"]]$t$type, "number")
  expect_identical(seen[[2]]$params$cursor, "")
  expect_identical(seen[[3]]$params$cursor, "next + /")
  expect_identical(client$call_tool("tool2")$content[[1]]$text, "pong")
  expect_match(mcp_serialize(seen[[4]]), '"arguments":{}', fixed = TRUE)
  expect_true(all(vapply(seen, function(x) {
    identical(x$params[["_meta"]][[mcp_version_key]], mcp_modern)
  }, logical(1))))
  client$close()
  expect_error(client$list_tools(), "closed")
})

test_that("malformed results and cursor loops fail explicitly", {
  client <- loopback_client(function(msg, dispatch) {
    jsonrpc_response(list(resources = list(), nextCursor = "loop"), msg$id)
  })
  expect_error(client$list_resources(), "repeated")
  expect_error(client$list_prompts(), "Invalid prompts")
  expect_error(client$request("ping", timeout = Inf), "positive")
  expect_error(mcp_unwrap(list(result = list())), "Malformed")
})

test_that("real Rscript handles stdio, progress, interactive requests and pagination", {
  for (version in c("auto", "2025-11-25")) {
    progress <- numeric()
    cl <- fixture_client(protocol_version = version,
      on_progress = function(p) progress <<- c(progress, p$progress),
      elicitation_handler = function(p) list(action = "accept", content = list(name = "Ada")))
    tryCatch({
      expect_identical(cl$protocol_version, if (version == "auto") mcp_modern else version)
      expect_identical(cl$server_info$name, "roundtrip")
      expect_length(cl$list_tools(), 4)
      expect_identical(cl$call_tool("noop")$content[[1]]$text, "pong")
      expect_identical(cl$call_tool("echo", list(x = "\u6d4b\u8bd5"))$structuredContent$x, "\u6d4b\u8bd5")
      expect_equal(progress, 1:2)
      expect_identical(cl$call_tool("ask")$content[[1]]$text, "Ada")
      expect_identical(cl$read_resource("data://one")$contents[[1]]$blob, "AQID")
      expect_length(cl$list_resource_templates(), 1)
      expect_identical(cl$read_resource("data://item/a%20b")$contents[[1]]$text, "a b")
      expect_error(cl$get_prompt("hello"), class = "mcp_rpc_error")
      expect_identical(cl$get_prompt("hello", list(name = "Ada"))$messages[[1]]$content$text,
                       "Hello Ada")
    }, finally = cl$close())
    expect_false(cl$is_alive())
  }
})

test_that("cancel and timeout leave the next request usable", {
  cl <- fixture_client(on_progress = function(p) cl$cancel())
  on.exit(cl$close())
  expect_error(cl$call_tool("slow"), class = "mcp_cancelled")
  expect_identical(cl$call_tool("noop")$content[[1]]$text, "pong")
  expect_error(cl$call_tool("slow", timeout = 0.001), class = "mcp_timeout")
  expect_identical(cl$call_tool("noop")$content[[1]]$text, "pong")
})

test_that("a router alias always calls the original downstream name", {
  make_client <- function(tag) loopback_client(function(msg, dispatch) {
    reply <- if (msg$method == "tools/list") {
      list(tools = list(list(name = "echo", description = "echo",
                             inputSchema = mcp_schema(aisdk::z_empty_object()))))
    } else list(content = list(mcp_text(paste(tag, msg$params$name))))
    jsonrpc_response(reply, msg$id)
  })
  router <- mcp_router()
  router$add_client("one", make_client("first"))
  router$add_client("two", make_client("second"))
  expect_identical(names(router$list_tools()), c("echo", "two_echo"))
  expect_identical(router$call_tool("two_echo")$content[[1]]$text, "second echo")
  expect_identical(router$as_sdk_tools()$two_echo$run(list()), "second echo")
  expect_equal(router$status()$clients[[2]]$tools, 1)
  router$remove_client("one")
  expect_identical(router$call_tool("echo")$content[[1]]$text, "second echo")
  router$close()
  expect_equal(router$status()$total_tools, 0L)
})
