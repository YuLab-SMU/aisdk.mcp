# The server as an MCP client actually runs it: a separate Rscript process,
# requests on its standard input, responses on its standard output.
#
# `process_message()` skips the transport, which is how a server that read
# `stdin()` -- R's console, not the process stdin, under Rscript -- passed every
# test while exiting at once for every real client. These tests go through the
# pipe.

stdio_server_script <- function(dir) {
  # Run against the code under test: the source tree when it was loaded with
  # pkgload, the installed package otherwise (R CMD check).
  source_dir <- ""
  if (requireNamespace("pkgload", quietly = TRUE) &&
      pkgload::is_dev_package("aisdk.mcp")) {
    source_dir <- getNamespaceInfo("aisdk.mcp", "path")
  }
  script <- file.path(dir, "server.R")
  writeLines(c(
    "suppressMessages(library(aisdk))",
    sprintf("src <- %s", deparse(source_dir)),
    "if (nzchar(src)) suppressMessages(pkgload::load_all(src, quiet = TRUE)) else suppressMessages(library(aisdk.mcp))",
    "state <- new.env(); state$n <- 0L",
    "srv <- create_mcp_server('stdio-test', '0.0.1')",
    "srv$add_tool(tool(name = 'bump', description = 'add to a counter kept in the session',",
    "  parameters = z_object(by = z_number(description = 'step')),",
    "  execute = function(args) { state$n <- state$n + as.integer(args$by); paste('n =', state$n) }))",
    "srv$add_tool(tool(name = 'noisy', description = 'prints to stdout',",
    "  parameters = z_object(x = z_string(description = 'unused')),",
    "  execute = function(args) { print(head(mtcars, 2)); cat('progress 50%\\n'); 'done' }))",
    "srv$listen()"
  ), script)
  script
}

run_stdio_session <- function(requests) {
  skip_if_not_installed("processx")
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  script <- stdio_server_script(dir)
  proc <- processx::process$new(
    file.path(R.home("bin"), "Rscript"), script,
    stdin = "|", stdout = "|", stderr = "|",
    env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  )
  on.exit(if (proc$is_alive()) proc$kill(), add = TRUE)
  for (r in requests) {
    proc$write_input(paste0(jsonlite::toJSON(r, auto_unbox = TRUE), "\n"))
  }
  close(proc$get_input_connection())
  proc$wait(timeout = 60000)
  lines <- proc$read_all_output_lines()
  list(lines = lines[nzchar(lines)], stderr = proc$read_all_error())
}

parse_responses <- function(lines) {
  lapply(lines, jsonlite::fromJSON, simplifyVector = FALSE)
}

init_request <- list(jsonrpc = "2.0", id = 1, method = "initialize",
  params = list(protocolVersion = "2025-06-18", capabilities = structure(list(), names = character(0)),
    clientInfo = list(name = "test", version = "0")))

test_that("a server launched with Rscript reads requests from the process stdin", {
  session <- run_stdio_session(list(
    init_request,
    list(jsonrpc = "2.0", method = "notifications/initialized"),
    list(jsonrpc = "2.0", id = 2, method = "tools/list")
  ))
  expect_length(session$lines, 2L)
  responses <- parse_responses(session$lines)
  expect_equal(responses[[1]]$id, 1)
  expect_equal(responses[[1]]$result$serverInfo$name, "stdio-test")
  expect_equal(responses[[2]]$id, 2)
  expect_setequal(vapply(responses[[2]]$result$tools, function(t) t$name, ""),
    c("bump", "noisy"))
})

test_that("state held by the server survives between calls", {
  session <- run_stdio_session(list(
    init_request,
    list(jsonrpc = "2.0", id = 2, method = "tools/call",
      params = list(name = "bump", arguments = list(by = 2))),
    list(jsonrpc = "2.0", id = 3, method = "tools/call",
      params = list(name = "bump", arguments = list(by = 3)))
  ))
  responses <- parse_responses(session$lines)
  expect_equal(responses[[2]]$result$content[[1]]$text, "n = 2")
  expect_equal(responses[[3]]$result$content[[1]]$text, "n = 5")
})

test_that("what a tool prints never reaches the protocol stream", {
  session <- run_stdio_session(list(
    init_request,
    list(jsonrpc = "2.0", id = 2, method = "tools/call",
      params = list(name = "noisy", arguments = list(x = "a")))
  ))
  # Every line on stdout is a JSON-RPC message: printed rows used to arrive
  # between them, and a conforming client drops the connection on those.
  parsed <- lapply(session$lines, function(l) tryCatch(jsonlite::fromJSON(l), error = function(e) NULL))
  expect_false(any(vapply(parsed, is.null, logical(1))))
  expect_length(session$lines, 2L)
  content <- parse_responses(session$lines)[[2]]$result$content
  expect_equal(content[[1]]$text, "done")
  # The printed text is kept, as a second text item.
  expect_match(content[[2]]$text, "Mazda RX4", fixed = TRUE)
  expect_match(content[[2]]$text, "progress 50%", fixed = TRUE)
})

test_that("ping gets an empty result over the pipe", {
  session <- run_stdio_session(list(
    init_request,
    list(jsonrpc = "2.0", id = 9, method = "ping")
  ))
  ping <- parse_responses(session$lines)[[2]]
  expect_equal(ping$id, 9)
  expect_null(ping$error)
  expect_identical(session$lines[[2]], '{"jsonrpc":"2.0","result":{},"id":9}')
})

test_that("the server answers with the protocol version the client asked for, when it speaks it", {
  server <- McpServer$new("v")
  ask <- function(version) {
    req <- sprintf('{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"%s"}}', version)
    server$process_message(req)$result$protocolVersion
  }
  expect_equal(ask("2025-06-18"), "2025-06-18")
  expect_equal(ask("2024-11-05"), "2024-11-05")
  # An unknown revision gets the newest one this server speaks.
  expect_equal(ask("2099-01-01"), "2025-11-25")
})

test_that("a tool's character vector comes back as one text, not a deparsed list", {
  server <- McpServer$new("t")
  server$add_tool(tool(name = "lines", description = "two lines",
    parameters = z_object(x = z_string(description = "unused")),
    execute = function(args) c("first", "second")))
  resp <- server$process_message(
    '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"lines","arguments":{"x":"unused"}}}')
  expect_equal(resp$result$content[[1]]$text, "first\nsecond")
})
