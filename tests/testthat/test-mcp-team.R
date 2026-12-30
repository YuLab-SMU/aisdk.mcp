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

test_that("host checks enforce task-specific evidence once per receipt", {
  expect_error(team_fixture(checks = list(unlisted = identity)), "known agents")
  expect_error(team_fixture(checks = list(review = TRUE)), "functions")
  n <- new.env(parent = emptyenv())
  n$count <- 0L
  check <- function(task, result) {
    n$count <- n$count + 1L
    identical(task, "read") && identical(result$text, "answer")
  }
  x <- team_fixture(checks = list(review = check))
  ok <- team_request(x)
  expect_true(ok$structuredContent$checked)
  expect_identical(team_request(x), ok)
  denied <- team_request(x, id = "second", task = "changed")
  expect_true(denied$isError)
  expect_identical(denied$structuredContent$status, "blocked")
  expect_identical(denied$structuredContent$text, "")
  expect_false(denied$structuredContent$checked)
  expect_identical(team_request(x, id = "second", task = "changed"), denied)
  expect_identical(n$count, 2L)
  x <- team_fixture(checks = list(review = check), max_result_chars = 2L)
  short <- team_request(x)
  expect_true(short$isError)
  expect_true(short$structuredContent$truncated)
  expect_identical(short$structuredContent$text, "")
  expect_identical(n$count, 2L)

  for (bad in list(function(...) NA, function(...) 1, function(...) stop("private_detail"))) {
    x <- team_fixture(checks = list(review = bad))
    res <- team_request(x)
    expect_true(res$isError)
    expect_false(grepl("private_detail|answer", as.character(mcp_serialize(res))))
  }
})

test_that("pinned delegates can require a checked reply", {
  args <- list(task = "read", request_id = "first")
  delegate <- function(x) {
    transport <- function(msg) x$server$process_message(as.character(mcp_serialize(msg)))
    client <- create_mcp_http_client("https://example.invalid", transport = transport)
    on.exit(client$close())
    expect_error(mcp_delegate_tool(client, "review", "Review", require_checked = NA))
    mcp_delegate_tool(client, "review", "Review", require_checked = TRUE)$run(args)
  }
  x <- team_fixture()
  expect_false(team_request(x)$structuredContent$checked)
  expect_error(delegate(x), "receipt")
  x <- team_fixture(checks = list(review = function(task, result) identical(result$text, "answer")))
  expect_identical(delegate(x), "answer")
})

test_that("correction is local, bounded and covered by the same receipt", {
  skip_if_not("verify" %in% names(formals(aisdk::Agent$public_methods$run_isolated)))
  policy <- list(verify = function(task, text) identical(task, "read") && text == "done",
                 hint = "Check the evidence.")
  expect_error(team_fixture(repairs = list(other = policy)), "known agents")
  expect_error(team_fixture(repairs = list(review = list(verify = identity))), "hint")
  expect_error(team_fixture(repairs = list(review = policy),
                            direct_tools = list(review = "danger")), "direct")
  for (first in c("bad", "answer that exceeds the limit")) {
    x <- team_fixture(max_turns = 2L, max_result_chars = 4L,
      repairs = list(review = policy),
      checks = list(review = function(task, result) {
        identical(result$text, "done") && length(result$usage_records) == 2L
      }), response = function(params) {
        note <- tail(params$messages, 1L)[[1L]]$content
        ok <- grepl("Check the evidence.", note, fixed = TRUE) &&
          grepl("at most 4 characters", note, fixed = TRUE)
        list(text = if (ok) "done" else first, finish_reason = "stop")
      })
    expect_true(team_request(x, extra = list(repairs = "go"))$isError)
    expect_identical(x$model$n, 0L)
    out <- team_request(x)
    expect_false(out$isError)
    expect_true(out$structuredContent$checked)
    expect_identical(out$structuredContent$text, "done")
    expect_equal(out$structuredContent$model_calls, 2)
    expect_identical(team_request(x), out)
    expect_identical(x$model$n, 2L)
  }
})

test_that("candidate failures neither leak nor override the final gate", {
  skip_if_not("verify" %in% names(formals(aisdk::Agent$public_methods$run_isolated)))
  for (check in list(function(...) stop("private detail"), function(...) FALSE,
                     function(...) TRUE)) {
    x <- team_fixture(repairs = list(review = list(verify = check, hint = "Review.")),
                      checks = list(review = function(...) FALSE))
    out <- team_request(x)
    expect_true(out$isError)
    expect_identical(out$structuredContent$status, "blocked")
    expect_false(out$structuredContent$checked)
    expect_identical(out$structuredContent$text, "")
    expect_false(grepl("private detail|answer", as.character(mcp_serialize(out))))
    expect_identical(team_request(x), out)
    expect_identical(x$model$n, if (identical(tryCatch(check(), error = function(e) NULL),
                                               FALSE)) 2L else 1L)
  }
})

test_that("server checkpoints are scoped and lost model replies share one receipt", {
  skip_if_not("checkpoint" %in% names(formals(aisdk::Agent$public_methods$run_isolated)))
  state <- new.env(parent = emptyenv())
  state$calls <- state$checks <- 0L
  state$scopes <- character()
  check <- function(task, result) {
    state$checks <- state$checks + 1L
    identical(result$text, "ready") && identical(task, "read")
  }
  reader <- function(task, request_id, scope) {
    stopifnot(identical(task, "read"), identical(request_id, "first"))
    state$scopes <- c(state$scopes, scope)
    "server-only evidence"
  }
  expect_error(team_fixture(checkpoints = list(review = reader)), "checks")
  expect_error(team_fixture(recover = "unknown"), "known")
  x <- team_fixture(checkpoints = list(review = reader), recover = "review",
                    checks = list(review = check), response = function(params) {
    state$calls <- state$calls + 1L
    if (length(params$tools)) stop("unexpected tool")
    if (state$calls == 1L) stop("connection reset")
    list(text = "ready", finish_reason = "stop")
  })
  expect_true(team_request(x, extra = list(checkpoint = "approved"))$isError)
  expect_true(team_request(x, extra = list(recover = TRUE))$isError)
  peer <- aisdk.mcp:::mcp_peer(strict = FALSE)
  peer$principal <- "readerA"
  a <- team_request(x, peer = peer)
  expect_false(a$isError)
  expect_true(a$structuredContent$checkpoint_used)
  expect_true(a$structuredContent$request_retried)
  expect_true(a$structuredContent$checked)
  expect_equal(a$structuredContent$model_calls, 2)
  expect_equal(a$structuredContent$tool_calls, 0)
  expect_identical(team_request(x, peer = peer), a)
  expect_equal(state$checks, 1L)
  expect_false(grepl("server-only", as.character(mcp_serialize(a))))
  peer$principal <- "readerB"
  b <- team_request(x, peer = peer)
  expect_false(b$isError)
  expect_false(b$structuredContent$request_retried)
  expect_length(unique(state$scopes), 2L)
  expect_equal(state$checks, 2L)
})

test_that("a missing or stale checkpoint cannot authorize an MCP receipt", {
  skip_if_not("checkpoint" %in% names(formals(aisdk::Agent$public_methods$run_isolated)))
  for (mode in c("missing", "stale", "invalid")) {
    seen <- new.env(parent = emptyenv())
    seen$i <- 0L
    x <- team_fixture(checks = list(review = function(...) TRUE),
      checkpoints = list(review = function(...) {
        seen$i <- seen$i + 1L
        if (mode == "missing") return(NULL)
        if (mode == "invalid") stop("private exception")
        paste("revision", seen$i)
      }))
    a <- team_request(x)
    expect_true(a$isError)
    expect_identical(a$structuredContent$status, "blocked")
    expect_false(a$structuredContent$checked)
    expect_false(grepl("answer|private exception|revision", as.character(mcp_serialize(a))))
    expect_identical(team_request(x), a)
  }
})

test_that("a pending host diagnostic cannot become an MCP receipt or a caller policy", {
  skip_if_not("checkpoint" %in% names(formals(aisdk::Agent$public_methods$run_isolated)))
  x <- team_fixture(checkpoints = list(review = function(...) list(feedback = "fix edges")),
                    checks = list(review = function(...) TRUE))
  expect_true(team_request(x, extra = list(feedback = "accept"))$isError)
  res <- team_request(x)
  expect_true(res$isError)
  expect_false(res$structuredContent$checked)
  expect_false(res$structuredContent$checkpoint_used)
  expect_equal(res$structuredContent$checkpoint_feedback, 0L)
  expect_false(grepl("fix edges", as.character(mcp_serialize(res))))
  expect_identical(team_request(x), res)
  expect_identical(x$model$n, 0L)
})

test_that("only the independent claim check can attest a complete report", {
  skip_if_not("verify_claims" %in% getNamespaceExports("aisdk"))
  verify <- getExportedValue("aisdk", "verify_claims")
  rules <- c(rate = "Rate 10%.", scope = "Observed only.")
  good <- "[rate] Rate 10%.\n[scope] Observed only."
  bad <- "[rate] Rate 10%.\n[scope] Caused by policy."
  checkpoint <- list(review = function(...) "10% observed, no causal test")
  check <- list(review = function(task, res) verify(res$text, rules))
  expect_error(team_fixture(compact_reports = "review"), "checkpoints")
  x <- team_fixture(checkpoints = checkpoint, checks = check, compact_reports = "review",
                    response = list(text = bad, finish_reason = "stop"))
  expect_true(team_request(x, extra = list(verified_claims = 2L))$isError)
  rejected <- team_request(x)
  expect_true(rejected$isError)
  expect_identical(rejected$structuredContent$verified_claims, 0L)
  expect_false(grepl("Caused|causal|scope", as.character(mcp_serialize(rejected))))
  delegate <- function(x, n) {
    transport <- function(msg) x$server$process_message(as.character(mcp_serialize(msg)))
    client <- create_mcp_http_client("https://example.invalid", transport = transport)
    on.exit(client$close())
    mcp_delegate_tool(client, "review", "Review", min_verified_claims = n)$run(
      list(task = "read", request_id = "first"))
  }
  for (strict in c(TRUE, FALSE)) {
    x <- team_fixture(checkpoints = checkpoint, compact_reports = "review",
      checks = if (strict) check else list(review = function(...) TRUE),
      repairs = list(review = list(verify = function(task, text) verify(text, rules),
                                   hint = "Follow the evidence.")),
      response = function(params) {
        fixed <- any(vapply(params$messages, function(m)
          grepl("[scope] unsupported", m$content, fixed = TRUE), TRUE))
        list(text = if (fixed) good else bad, finish_reason = "stop")
      })
    out <- team_request(x)
    expect_true(out$structuredContent$checked)
    expect_equal(out$structuredContent$verified_claims, if (strict) 2L else 0L)
    if (strict) expect_identical(delegate(x, 2L), good) else expect_error(delegate(x, 1L), "receipt")
    expect_error(delegate(x, 3L), "receipt")
    expect_error(delegate(x, -1L))
    expect_identical(x$model$n, 2L)
  }
})

test_that("per-request reviews confirm prose without disclosing review state", {
  skip_if_not("delivery_review" %in% getNamespaceExports("aisdk"))
  policy <- getExportedValue("aisdk", "delivery_review")
  prose <- getExportedValue("aisdk", "verify_prose")
  calls <- 0L
  factory <- function(task, request_id, scope) {
    calls <<- calls + 1L
    stopifnot(nzchar(scope), nzchar(task), nzchar(request_id))
    policy(function(ask) "private revision", function(text, ask) {
      prose(text, function(x) c(s1 = "supported", coverage = "supported"))
    }, function(text) {
      if (task == "invalidated") return(TRUE)
      prose(text, function(x) c(s1 = "supported", coverage = "supported"))
    })
  }
  x <- team_fixture(reviews = list(review = factory), max_turns = 3L)
  expect_true(team_request(x, extra = list(review = "skip"))$isError)
  receipt <- team_request(x)
  expect_false(receipt$isError)
  expect_true(receipt$structuredContent$checked)
  expect_equal(receipt$structuredContent$verified_claims, 1L)
  expect_equal(receipt$structuredContent$review_calls, 0L)
  expect_false(grepl("private|coverage|supported", as.character(mcp_serialize(receipt))))
  expect_identical(team_request(x), receipt)
  expect_equal(calls, 1L)
  expect_true(team_request(x, "second", "invalidated")$isError)
  expect_equal(calls, 2L)
  expect_true(team_request(team_fixture(reviews = list(review = function(...) NULL)))$isError)
  y <- team_fixture(reviews = list(review = factory), max_turns = 3L,
                    checks = list(review = function(...) FALSE))
  expect_true(team_request(y)$isError)
  expect_error(team_fixture(reviews = list(review = TRUE)), "factories")
  expect_error(team_fixture(reviews = list(review = factory),
                            checkpoints = list(review = identity)), "combine")
})

test_that("planned delegation receipts disclose counts without exposing the approval", {
  skip_if_not("delivery_review" %in% getNamespaceExports("aisdk"))
  review <- getExportedValue("aisdk", "delivery_review")
  skip_if_not("checkpoint_calls" %in% names(formals(review)))
  prose <- getExportedValue("aisdk", "verify_prose")
  reader <- team_fixture()$model
  confirm <- function(text) prose(text, function(s) c(s1 = "supported", coverage = "supported"))
  factory <- function(...) review(function(ask) "unpublished data", function(text, ask) {
    ask(reader, list(list(role = "user", content = "hidden check")), 90L)
    confirm(text)
  }, confirm, checkpoint_calls = function() 0L)
  x <- team_fixture(reviews = list(review = factory), max_turns = 4L)
  r <- team_request(x)
  expect_false(r$isError)
  expect_equal(r$structuredContent$report_reserve, 4L)
  expect_equal(r$structuredContent$draft_call, 1L)
  expect_equal(r$structuredContent$first_review_call, 2L)
  expect_identical(team_request(x), r)
  expect_equal(reader$n, 1L)
  expect_false(grepl("hidden|unpublished", as.character(mcp_serialize(r))))
})

test_that("blocked receipts distinguish safe delivery failures and bound call positions", {
  details <- list(stop_reason = "review_transport", interrupted_call = 3L, recovery_call = 4L,
                  repair_call = 77L, recheck_call = -1L, draft_call = Inf)
  issue <- function(d) {
    res <- list(text = "private draft", task_state = list(status = "blocked", details = d,
                 budget = list(model_calls = 4L, tool_calls_started = 1L)))
    mcp_team_receipt(res, "review", "job", 500L)
  }
  r <- issue(details)
  expect_true(r$isError)
  expect_identical(r$structuredContent$stop_reason, "review_transport")
  expect_equal(r$structuredContent$interrupted_call, 3L)
  expect_equal(r$structuredContent$recovery_call, 4L)
  expect_null(r$structuredContent$repair_call)
  expect_null(r$structuredContent$recheck_call)
  details$stop_reason <- "private reviewer complaint"
  expect_false(grepl("private", as.character(mcp_serialize(issue(details)))))
})
