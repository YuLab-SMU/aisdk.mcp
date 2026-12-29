test_that("HTTP mirror rules encode unsafe values and check mismatches", {
  schema <- list(type = "object", properties = list(
    region = list(type = "string", "x-mcp-header" = "Region"),
    active = list(type = "boolean", "x-mcp-header" = "Enabled")))
  params <- list(name = "echo", arguments = list(region = "a\r\nb", active = FALSE),
                 `_meta` = mcp_meta(mcp_object(), list(name = "test", version = "1")))
  msg <- jsonrpc_request("tools/call", params, 1L)
  headers <- c(mcp_standard_headers(msg), mcp_custom_headers(schema, params$arguments))
  names(headers) <- tolower(names(headers))
  expect_identical(headers[["mcp-param-enabled"]], "false")
  expect_match(headers[["mcp-param-region"]], "=?base64?", fixed = TRUE)
  expect_true(mcp_headers_match(msg, headers, schema))
  headers[["mcp-name"]] <- "other"
  expect_false(mcp_headers_match(msg, headers, schema))
  schema$properties$active[["x-mcp-header"]] <- "region"
  expect_error(mcp_header_map(schema), "duplicate")
  expect_error(mcp_http("https://example.org", list(Host = "other"), NULL, 3), "Reserved")
  expect_error(mcp_http_url("https://user:pass@example.org"), "credentials")
  expect_error(mcp_http_url("http://example.org", TRUE), "HTTPS")
  expect_error(mcp_oauth(client_id = "public"), "issuer")
  expect_identical(mcp_challenge_param('Bearer error="insufficient_scope", scope="a b"', "scope"),
                   "a b")
  expect_identical(mcp_origin("https://example.org/path"), mcp_origin("https://example.org:443"))
})

test_that("SSE parser joins lines, ignores comments and tracks resume information", {
  resp <- new.env(parent = emptyenv())
  resp$done <- TRUE
  resp$chunks <- list(charToRaw(": comment\r\nid: 10\r\nretry: 20\r\nevent: message\r\ndata: a\r"),
                      charToRaw("\ndata: b\r\n\r\n"))
  stream <- mcp_stream(resp)
  event <- mcp_next_event(stream, mcp_now() + 2)
  expect_identical(event$type, "message")
  expect_identical(event$data, "a\nb")
  expect_identical(stream$id, "10")
  expect_equal(stream$retry, 0.02)
  expect_null(mcp_next_event(stream, mcp_now() + 2))
})

test_that("unsafe and ambiguous HTTP headers cannot enter a request", {
  expect_error(mcp_validate_headers(list("Name\n" = "bad")), "Invalid")
  expect_error(mcp_validate_headers(list(Name = "a\r\nX: bad")), "Invalid")
  expect_error(mcp_validate_headers(list(Name = "a", name = "b")), "duplicate")
  expect_error(mcp_validate_headers(list(Name = c("a", "b"))), "Invalid")
  expect_error(mcp_header_value(2^53), "Unsafe")
  expect_identical(mcp_header_value(""), "")
  expect_false(identical(mcp_header_value("=?base64?YQ==?="), "=?base64?YQ==?="))
})

test_that("discovery builds a registry search without executing any command", {
  req <- mcp_registry_request("https://example.org/registry", "a & b", "x+y/?")
  url <- httr2::url_parse(req$url)
  expect_identical(url$path, "/registry/v0.1/servers")
  expect_identical(url$query$search, "a & b")
  expect_identical(url$query$cursor, "x+y/?")
  d <- mcp_discover("https://example.org")
  expect_equal(nrow(d$list_endpoints()), 0L)
  d$register("local", "localhost", 8123L)
  expect_equal(d$list_endpoints()$port, 8123L)
  expect_error(d$scan_network(service_type = "-invalid"), "Invalid DNS-SD")
})
