# A private curl pool lets a legacy GET receive server requests while a POST
# is pending, including when the GET has delivered headers but no body yet.
mcp_http_open <- function(pool, target, method, headers, body, deadline, persistent,
                          pump = NULL) {
  mcp_validate_headers(headers)
  left <- min(.Machine$integer.max, ceiling(1000 * mcp_remaining(deadline)))
  handle <- curl::new_handle(url = target, followlocation = FALSE,
                             connecttimeout_ms = left, timeout_ms = if (persistent) 0 else left)
  if (!is.null(body)) curl::handle_setopt(handle, postfields = body)
  curl::handle_setopt(handle, customrequest = method)
  # The R curl binding converts whitespace-only input to "Name;".
  # libcurl would interpret "Name:" as a request to suppress the field.
  h <- lapply(headers, function(x) if (identical(x, "")) " " else x)
  curl::handle_setheaders(handle, .list = h)

  resp <- new.env(parent = emptyenv())
  resp$done <- FALSE
  resp$size <- 0
  resp$chunks <- list()
  resp$pool <- pool
  resp$handle <- handle
  curl::multi_add(handle, pool = pool,
    done = function(result) resp$done <- TRUE,
    fail = function(reason) {
      resp$error <- reason
      resp$done <- TRUE
    },
    data = function(bytes, final) {
      if (!length(bytes)) return(TRUE)
      resp$size <- resp$size + length(bytes)
      if (resp$size > 64 * 1024^2) {
        resp$error <- "MCP response too large"
        return(FALSE)
      }
      resp$chunks[[length(resp$chunks) + 1L]] <- bytes
      TRUE
    })
  ok <- FALSE
  on.exit(if (!ok) mcp_http_close(resp))
  repeat {
    mcp_http_tick(resp, deadline)
    info <- curl::handle_data(handle)
    if (resp$done || (info$status_code >= 200L && length(info$headers) &&
        endsWith(rawToChar(info$headers), "\r\n\r\n"))) break
    if (!is.null(pump)) pump()
    Sys.sleep(0.002)
  }
  resp$status <- info$status_code
  resp$headers <- curl::parse_headers_list(info$headers)
  resp$type <- tolower(trimws(sub(";.*", "", resp$headers[["content-type"]] %||% "")))
  ok <- TRUE
  resp
}

mcp_http_close <- function(resp) {
  if (!resp$done) curl::multi_cancel(resp$handle)
  resp$done <- TRUE
  invisible(NULL)
}

mcp_http_tick <- function(resp, deadline) {
  mcp_remaining(deadline)
  if (!resp$done) curl::multi_run(timeout = 0, pool = resp$pool)
  if (!is.null(resp$error)) {
    if (grepl("time(d ?out|out)", resp$error, ignore.case = TRUE)) {
      rlang::abort("MCP response timeout", class = "mcp_timeout")
    }
    stop("MCP transport error: ", resp$error)
  }
  invisible(NULL)
}

mcp_http_bytes <- function(resp) {
  bytes <- do.call(c, resp$chunks)
  resp$size <- 0
  resp$chunks <- list()
  bytes
}

mcp_http_body <- function(resp, deadline) {
  while (!resp$done) {
    mcp_http_tick(resp, deadline)
    if (!resp$done) Sys.sleep(0.002)
  }
  if (!length(resp$chunks)) return("")
  text <- rawToChar(mcp_http_bytes(resp))
  Encoding(text) <- "UTF-8"
  text
}

mcp_stream <- function(resp) {
  stream <- new.env(parent = emptyenv())
  stream$response <- resp
  stream$retry <- 1
  stream$event <- "message"
  stream$data <- character()
  stream$size <- 0L
  stream$buffer <- raw()
  stream
}

# Decode UTF-8 only after a full line arrives. Keep partial lines between
# poll() calls and allow CRLF even when its bytes span different packets.
mcp_stream_line <- function(stream, deadline) {
  resp <- stream$response
  repeat {
    mcp_http_tick(resp, deadline)
    if (length(resp$chunks)) {
      stream$buffer <- c(stream$buffer, mcp_http_bytes(resp))
      if (length(stream$buffer) > 64 * 1024^2) stop("MCP event too large")
    }
    bytes <- stream$buffer
    i <- match(as.raw(10L), bytes)
    if (!is.na(i)) {
      line <- rawToChar(bytes[seq_len(i - 1L)])
      stream$buffer <- bytes[-seq_len(i)]
      Encoding(line) <- "UTF-8"
      return(sub("\r$", "", line))
    }
    if (resp$done) return(NULL)
    Sys.sleep(0.003)
  }
}
