team_fixture <- function(..., response = list(text = "answer", finish_reason = "stop")) {
  skip_if_not(is.function(aisdk::Agent$public_methods$run_isolated))
  model <- R6::R6Class("TestTeamModel", inherit = aisdk::LanguageModelV1, public = list(
    n = 0L, last = NULL,
    format_tool_result = function(id, name, result) {
      list(role = "tool", tool_call_id = id, name = name, content = result)
    },
    do_generate = function(params) {
      self$n <- self$n + 1L
      self$last <- params
      if (is.function(response)) return(response(params))
      response
    }
  ))$new("mock", "team")
  danger <- aisdk::tool("danger", "Internal", aisdk::z_empty_object(), function() "secret")
  worker <- aisdk::create_agent("worker", "Review", model = model, tools = list(danger))
  list(server = mcp_team_server(list(review = worker), ...), model = model, worker = worker)
}

team_request <- function(x, id = "first", task = "read", agent = "review", extra = list(), peer = NULL) {
  args <- c(list(agent = agent, task = task, request_id = id), extra)
  msg <- list(jsonrpc = "2.0", id = 1, method = "tools/call",
              params = list(name = "delegate_task", arguments = args))
  x$server$process_message(as.character(mcp_serialize(msg)), peer)$result
}

test_that("closed inputs prevent caller-supplied capabilities and excessive work", {
  x <- team_fixture(max_task_chars = 5L)
  expect_identical(names(x$server$tools), "delegate_task")
  expect_error(mcp_team_server(list(review = x$worker), list(review = "danger")), "opt in")
  expect_error(mcp_team_server(list(review = x$worker), list(review = "foo")), "allowed_tools")
  for (field in c("tools", "model", "system", ".envir", "max_turns", "session")) {
    expect_true(team_request(x, extra = stats::setNames(list("bad"), field))$isError)
  }
  expect_true(team_request(x, task = "longer")$isError)
  expect_true(team_request(x, task = " ")$isError)
  expect_true(team_request(x, agent = "Manager")$isError)
  expect_true(team_request(x, id = "../")$isError)
  expect_identical(x$model$n, 0L)
  x$worker$system_prompt <- "changed after registration"
  expect_false(team_request(x)$isError)
  expect_length(x$model$last$tools, 0)
  expect_false(grepl("changed after registration", as.character(mcp_serialize(x$model$last$messages))))
})

test_that("scoped receipts deduplicate exact retries and reject conflicts and overload", {
  x <- team_fixture(max_receipts = 2L, max_result_chars = 3L)
  peer <- aisdk.mcp:::mcp_peer(strict = FALSE)
  expect_true(team_request(x, peer = peer)$isError)
  peer$principal <- "principal_A"
  a <- team_request(x, peer = peer)
  expect_false(a$isError)
  expect_true(a$structuredContent$truncated)
  expect_identical(a$structuredContent$text, "ans")
  expect_identical(a, team_request(x, peer = peer))
  expect_true(team_request(x, task = "change", peer = peer)$isError)
  expect_identical(x$model$n, 1L)
  peer$principal <- "principal_B"
  expect_false(team_request(x, task = "different", peer = peer)$isError)
  expect_true(team_request(x, id = "another", peer = peer)$isError)
  expect_identical(x$model$n, 2L)
  peer$principal <- "principal_A"
  expect_identical(a, team_request(x, peer = peer))
})

test_that("internal errors and partial answers stay off the wire, including on retry", {
  for (response in list(function(...) stop("private_detail"),
                        list(text = "private_detail", finish_reason = "length"))) {
    x <- team_fixture(response = response)
    res <- team_request(x)
    expect_true(res$isError)
    expect_false(grepl("private_detail", as.character(mcp_serialize(res))))
    expect_identical(team_request(x), res)
    expect_identical(x$model$n, 1L)
  }
})

test_that("a manager delegates through a pinned tool and receives only verified text", {
  x <- team_fixture()
  transport <- function(msg) x$server$process_message(as.character(mcp_serialize(msg)))
  client <- create_mcp_http_client("https://example.invalid", transport = transport)
  on.exit(client$close())
  delegate <- mcp_delegate_tool(client, "review", "Review")
  args <- list(task = "test", request_id = "req1")
  expect_identical(delegate$run(args, envir = new.env()), "answer")
  expect_identical(delegate$run(args), "answer")
  expect_identical(x$model$n, 1L)
  expect_error(delegate$run(list(task = "changed", request_id = "req1")), "receipt")
  t <- client$as_sdk_tools()[[1]]
  scope <- new.env(parent = emptyenv())
  scope$secret <- "private_detail"
  reply <- t$run(c(args, list(agent = "review")), envir = scope)
  expect_identical(reply$structuredContent$text, "answer")
  expect_false(t$meta$delegatable)
  for (bad in list(list(agent = "other"), list(request_id = "bad"), list(status = "blocked"),
                   list(truncated = TRUE), list(text = strrep("x", 2049)))) {
    fake <- structure(list(call_tool = function(...) {
      list(structuredContent = utils::modifyList(reply$structuredContent, bad))
    }), class = "McpClient")
    expect_error(mcp_delegate_tool(fake, "review", "Review")$run(args), "receipt")
  }
})

test_that("direct worker answers come from a single approved tool observation", {
  x <- team_fixture(response = list(text = "ignored", finish_reason = "tool_calls",
    tool_calls = list(list(id = "one", name = "lookup", arguments = list(code = "x")))))
  x$worker$tools <- list(aisdk::tool("lookup", "Lookup", aisdk::z_object(code = aisdk::z_string()),
    function(code) paste0(code, "-007"), meta = list(delegatable = TRUE)))
  expect_error(mcp_team_server(list(review = x$worker), direct_tools = list(review = "lookup")),
               "sole allowed")
  x$server <- mcp_team_server(list(review = x$worker), allowed_tools = list(review = "lookup"),
                              direct_tools = list(review = "lookup"))
  out <- team_request(x)
  expect_false(out$isError)
  expect_identical(out$structuredContent$text, "x-007")
  expect_equal(out$structuredContent$model_calls, 1)
  expect_identical(team_request(x), out)
  expect_identical(x$model$n, 1L)
})
