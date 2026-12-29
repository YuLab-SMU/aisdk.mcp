test_that("wire JSON distinguishes objects, arrays, nulls and precise numbers", {
  payload <- list(caps = mcp_object(), tools = list(), x = pi, value = NULL)
  wire <- mcp_serialize(payload)
  expect_match(wire, '"caps":{}', fixed = TRUE)
  expect_match(wire, '"tools":[]', fixed = TRUE)
  expect_identical(mcp_deserialize(wire), payload)
  expect_error(mcp_object(list(1)), "named list")
  expect_error(mcp_object(list(x = 1, x = 2)), "unique")
  expect_null(mcp_deserialize("DESCRIPTION"))
  server <- create_mcp_server()
  expect_identical(server$process_message("[")$error$code, -32700L)
  expect_identical(server$process_message("[]")$error$code, -32600L)
  expect_identical(rpc(server, "tools/list", list())$error$code, -32602L)
  expect_null(rpc(server, "unknown", id = NULL))
  expect_match(mcp_serialize(rpc(server, "ping")), '"result":{}', fixed = TRUE)
})

test_that("schema checks precede execution and cover structured output", {
  s <- create_mcp_server()
  runs <- 0L
  schema <- list(type = "object", additionalProperties = FALSE, required = list("x"),
                 properties = list(x = list(type = "number", minimum = 0)))
  s$add_tool(function(x) {
    runs <<- runs + 1L
    list(x = x)
  }, "one", parameters = schema, output_schema = schema)
  call <- function(args) rpc(s, "tools/call", list(name = "one", arguments = args))$result
  for (args in list(mcp_object(), list(x = -1), list(x = "x"), list(x = 1, extra = 2))) {
    expect_true(call(args)$isError)
  }
  expect_identical(runs, 0L)
  expect_identical(call(list(x = pi))$structuredContent$x, pi)
  expect_identical(runs, 1L)
  expect_error(mcp_tool_result(list(x = -2), schema), "tool output")
  expect_error(mcp_validate(mcp_object(), list("$ref" = "file:///nope")), "local")
  expect_error(mcp_validate(mcp_object(), list(properties = list(
    a = list("$ref" = "https://example.org/nope")))), "local")
  local_schema <- list(type = "object", "$schema" = "https://json-schema.org/draft/2020-12/schema",
    "$defs" = list(t = list(type = "integer")), properties = list(x = list("$ref" = "#/$defs/t")))
  expect_error(mcp_validate(list(x = "bad"), local_schema), "integer")
})

test_that("R tables, rich media blocks and errors survive the aisdk bridge", {
  table <- mcp_tool_result(data.frame(id = 17L, label = "a"), NULL)
  expect_identical(table$structuredContent$rows, list(list(id = 17L, label = "a")))
  expect_length(mcp_tool_result(data.frame(id = integer()), NULL)$structuredContent$rows, 0L)
  image <- mcp_media(as.raw(1:3))
  expect_identical(image$data, "AQID")
  expect_identical(mcp_media(as.raw(1:3), "audio/wav")$type, "audio")
  value <- list(content = list(image, mcp_text("hi")), structuredContent = list(id = 1L))
  expect_identical(mcp_tool_result(value, NULL), value)
  client <- list(call_tool = function(name, args) value)
  tool <- mcp_sdk_tools(client, list(list(name = "demo", description = "demo")))[[1L]]
  expect_identical(tool$run(list()), value)
  value <- mcp_error_result("intentional")
  failure <- tryCatch(tool$run(list()), mcp_tool_error = identity)
  expect_s3_class(failure, "mcp_tool_error")
  expect_identical(failure$result, value)
})

test_that("embedded modern requests bind continuation state to the operation", {
  s <- create_mcp_server(ttl_ms = 50)
  s$add_tool(function(x) {
    req <- list(method = "roots/list", params = mcp_object())
    roots <- s$request_input(list(roots = req))
    paste(x, length(roots$roots$roots))
  }, "ask", parameters = aisdk::z_object(x = aisdk::z_string()))
  meta <- mcp_meta(list(roots = mcp_object()), list(name = "example", version = "1"))
  discover <- rpc(s, "server/discover", list(`_meta` = meta))$result
  expect_equal(discover$ttlMs, 50)
  expect_true(mcp_modern %in% discover$supportedVersions)
  p <- list(name = "ask", arguments = list(x = "a"), `_meta` = meta)
  result <- rpc(s, "tools/call", p)$result
  expect_identical(result$resultType, "input_required")
  p$inputResponses <- list(roots = list(roots = list()))
  p$requestState <- paste0("!", result$requestState)
  expect_identical(rpc(s, "tools/call", p)$error$code, -32602L)
  p$requestState <- result$requestState
  p$arguments$x <- "b"
  expect_identical(rpc(s, "tools/call", p)$error$code, -32602L)
  p$arguments$x <- "a"
  complete <- rpc(s, "tools/call", p)$result
  expect_identical(complete$resultType, "complete")
  expect_identical(complete$content[[1L]]$text, "a 0")
  p[["_meta"]][[mcp_caps_key]] <- mcp_object()
  expect_identical(rpc(s, "tools/call", p)$error$code, -32021L)
})

test_that("resource templates, prompts and completions respond with protocol shapes", {
  s <- create_mcp_server()
  s$add_resource_template("file:///tables/{id}", "tables", function(p) p$id)
  expect_identical(rpc(s, "resources/read", list(uri = "file:///tables/%2e%2e"))$error$code, -32602L)
  expect_identical(rpc(s, "resources/read", list(uri = "data://unknown"))$error$code, -32002L)
  s$add_prompt("simple", function(p) "hello")
  expect_true(mcp_array(rpc(s, "prompts/get", list(name = "simple"))$result$messages))
  s$set_completion(function(ref, argument, context) paste0(argument$value, seq_len(110L)))
  p <- list(ref = list(type = "ref/prompt", name = "simple"),
            argument = list(name = "value", value = "a"))
  terms <- rpc(s, "completion/complete", p)$result$completion
  expect_length(terms$values, 100L)
  expect_true(terms$hasMore)
  expect_equal(terms$total, 110L)
})

test_that("each supported revision works on a real pinned connection", {
  for (revision in mcp_versions) {
    client <- fixture_client(protocol_version = revision)
    tryCatch({
      expect_identical(client$protocol_version, revision)
      if (revision == mcp_modern) {
        expect_null(client$server_info)
        expect_true(revision %in% client$discover()$supportedVersions)
      }
      expect_identical(client$server_info$name, "roundtrip")
      expect_identical(client$call_tool("noop")$content[[1]]$text, "pong")
    }, finally = client$close())
  }
})

test_that("plots become PNGs and leave the active graphics device alone", {
  skip_if_not(capabilities("png"))
  old <- grDevices::dev.cur()
  img <- mcp_plot(function() graphics::plot(1:3))
  expect_identical(img$mimeType, "image/png")
  expect_identical(openssl::base64_decode(img$data)[1:4], as.raw(c(137, 80, 78, 71)))
  expect_identical(grDevices::dev.cur(), old)
})

test_that("server refuses malformed envelopes and checks lifecycle in transport mode", {
  server <- create_mcp_server()
  peer <- mcp_peer()
  send <- function(x) server$process_message(mcp_serialize(x), peer)
  expect_identical(send(jsonrpc_request("tools/list", id = 1L))$error$code, -32602L)
  expect_identical(send(list(jsonrpc = "2.0", methodExtra = "ping", id = 1L))$error$code, -32600L)
  expect_identical(send(jsonrpc_request("initialize", list(protocolVersion = "2025-11-25",
    capabilities = list(), clientInfo = list(name = "test", version = "1")), 1L))$error$code, -32602L)
  init <- mcp_initialize_request(list(name = "test", version = "1"))
  expect_identical(send(init)$result$protocolVersion, "2025-11-25")
  expect_null(send(mcp_initialized_notification()))
  expect_true(mcp_array(send(jsonrpc_request("tools/list", id = 2L))$result$tools))
  expect_identical(send(init)$error$code, -32602L)
})

test_that("only a valid named request may select an opted-in callback", {
  called <- FALSE
  handler <- function(p) {
    called <<- TRUE
    list(model = "local")
  }
  for (req in list(list(method = 1L), list(method = c(1L, 1L)),
                   list(method = "sampling/createMessage", params = "bad"),
                   list(method = "sampling/createMessage", params = list()))) {
    req$id <- 3L
    response <- mcp_response_for(req, list("sampling/createMessage" = handler))
    expect_identical(response$error$code, -32602L)
  }
  expect_false(called)
  expect_identical(mcp_schema(list(type = "object", properties = list()))$properties,
                   mcp_object())
  expect_identical(mcp_schema(list(type = "object", required = "id"))$required, list("id"))
})
