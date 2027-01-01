test_that("partial frames count bytes, resynchronize and do not accumulate", {
  f <- mcp_frames(8L)
  for (i in seq_len(512L)) {
    stopifnot(is.null(f$take("\u4e00\u4e00")), identical(f$take("ab\n"), "\u4e00\u4e00ab"))
  }
  f$take("\u4e00\u4e00\u4e00")
  for (i in seq_len(50)) f$take(strrep("x", 8192))
  expect_length(f$parts, 0L)
  expect_lte(nchar(f$header), 4096L)
  expect_s3_class(f$take("\n{}\r\n"), "mcp_oversize")
  expect_identical(f$take(), "{}\r")
  expect_null(f$take())
})

test_that("an oversized frame affects only its own RPC", {
  f <- function(s) mcp_oversize(s, function(msg) {
    expect_identical(msg$id, "abc")
    expect_equal(msg$error$code, -32600)
  })
  expect_null(f('{"jsonrpc":"2.0","method":"notifications/progress","params":{"id":23,'))
  expect_null(f('{"id":"abc","method":"ping","jsonrpc":"2.0","params":{'))
  msg <- f('{"jsonrpc":"2.0","id":8,"result":{"id":99,')
  expect_equal(msg$id, 8)
  expect_equal(msg$error$code, -32000)
  expect_error(f('{"jsonrpc":"2.0","result":{"id":99,'), class="mcp_frame_error")
})

test_that("a real stdio peer survives noise, oversized events and response loss", {
  file <- tempfile(fileext = ".R")
  on.exit(unlink(file))
  writeLines(c(
    'f <- file("stdin", "r")',
    'for (i in 1:3) {',
    '  readLines(f, 1L)',
    '  cat(strrep("e", 150000), file=stderr())',
    '  cat(\'{"jsonrpc":"2.0","method":"notifications/progress","params":{"x":"\',',
    '      strrep("a", 125000), \'"}}\\n\', sep="")',
    '  cat(\'{"jsonrpc":"2.0","id":\',i,\',"result":{"x":"\',',
    '      if(i==2) strrep("b",130000) else "yes",\'"}}\\n\', sep="")',
    '  flush(stdout())',
    '}'), file)
  p <- mcp_stdio(file.path(R.home("bin"), "Rscript"), c("--vanilla", file), NULL, TRUE, 512)
  on.exit(p$close(), add = TRUE)
  call <- function(i) p$exchange(jsonrpc_request("ping", id=i), identity, mcp_now()+10, NULL)
  expect_identical(call(1)$result$x, "yes")
  expect_equal(call(2)$error$code, -32000)
  expect_identical(call(3)$result$x, "yes")
})
