# Preserve text convenience for plain results. Rich output and errors carry
# the complete result, including content ordering, structuredContent and _meta.
mcp_sdk_tools <- function(client, definitions) {
  lapply(definitions, function(def) {
    force(def)
    schema <- def$inputSchema %||% list(type = "object", properties = mcp_object())
    schema <- structure(schema, class = c("z_schema", "z_object", "list"))
    tool(
      name = def$name, description = def$description %||% "",
      parameters = schema, meta = list(mcp = def, delegatable = FALSE),
      execute = function(args) {
        # Tool$run adds a local R environment when used inside a session.
        # It is never part of a remote tool's arguments.
        args[[".envir"]] <- NULL
        result <- client$call_tool(def$name, args)
        if (isTRUE(result$isError)) {
          text <- vapply(result$content, function(x) x$text %||% "", character(1))
          rlang::abort(paste("MCP tool failed:", paste(text, collapse = "\n")),
                       class = "mcp_tool_error", result = result)
        }
        if (length(result$content) &&
            all(vapply(result$content, function(x) identical(x$type, "text"), logical(1))) &&
            !"structuredContent" %in% names(result)) {
          return(paste(vapply(result$content, `[[`, character(1), "text"), collapse = "\n"))
        }
        result
      }
    )
  })
}

mcp_text <- function(text) list(type = "text", text = enc2utf8(text))

#' Create an MCP media block
#'
#' @param data Raw bytes of an image or audio file.
#' @param mime_type Media type such as `image/png` or `audio/wav`.
#' @return A content block suitable for a tool or prompt.
#' @export
mcp_media <- function(data, mime_type = "image/png") {
  if (!is.raw(data) || !mcp_string(mime_type) || !grepl("^(image|audio)/.+", mime_type)) {
    stop("Supply raw bytes and an image or audio MIME type")
  }
  list(type = sub("/.*", "", mime_type), data = as.character(openssl::base64_encode(data)),
       mimeType = mime_type)
}

#' Render a plot as an MCP PNG image
#'
#' @param plot A ggplot object or a zero-argument R plotting function.
#' @param width,height Pixel dimensions.
#' @return An image content block. Requires a working PNG graphics device.
#' @export
mcp_plot <- function(plot, width = 800, height = 600) {
  path <- tempfile(fileext = ".png")
  on.exit(unlink(path))
  grDevices::png(path, width = width, height = height)
  tryCatch(if (is.function(plot)) plot() else print(plot),
           finally = grDevices::dev.off())
  mcp_media(readBin(path, "raw", file.size(path)))
}

mcp_tool_result <- function(value, output_schema) {
  if (inherits(value, "ggplot")) value <- mcp_plot(value)
  if (is.null(output_schema) && is.character(value) && length(value) > 1L) {
    value <- paste(value, collapse = "\n")
  }
  if (is.list(value) && !is.data.frame(value) && is.list(value[["content"]]) &&
      mcp_array(value[["content"]])) {
    result <- value
  } else if (is.list(value) && !is.data.frame(value) &&
             isTRUE(value[["type"]] %in% c("image", "audio", "text", "resource", "resource_link"))) {
    result <- list(content = list(value))
  } else if (is.atomic(value) && length(value) == 1L && is.null(output_schema) && !is.raw(value)) {
    text <- if (is.numeric(value)) as.character(mcp_serialize(value)) else as.character(value)
    result <- list(content = list(mcp_text(text)))
  } else {
    if (is.data.frame(value)) {
      value <- list(rows = value)
    } else if (!mcp_is_object(value) && (is.null(output_schema) ||
               identical(output_schema$type, "object"))) {
      value <- list(result = value)
    }
    # Normalize R-only types (data frames, dates, factors) to their wire shape.
    text <- as.character(mcp_serialize(value))
    result <- list(content = list(mcp_text(text)), structuredContent = mcp_deserialize(text))
  }
  if (!isTRUE(result$isError) && !is.null(output_schema)) {
    if (!"structuredContent" %in% names(result)) stop("Missing structuredContent")
    mcp_validate(result$structuredContent, output_schema, "tool output")
  }
  result
}

mcp_resource_contents <- function(uri, mime, value) {
  block <- list(uri = uri, mimeType = mime)
  if (is.raw(value)) {
    block$blob <- as.character(openssl::base64_encode(value))
  } else {
    block$text <- if (mcp_string(value)) value else as.character(mcp_serialize(value))
  }
  list(contents = list(block))
}

mcp_template_match <- function(template, uri) {
  positions <- gregexpr("\\{[A-Za-z0-9_.-]+\\}", template)[[1L]]
  if (positions[1L] < 0L) return(NULL)
  keys <- substring(template, positions + 1L, positions + attr(positions, "match.length") - 2L)
  parts <- strsplit(paste0(template, "!"), "\\{[A-Za-z0-9_.-]+\\}")[[1L]]
  pattern <- paste0("^", paste0("\\Q", parts, "\\E", collapse = "([^/?#]+)"), "$")
  match <- regmatches(paste0(uri, "!"), regexec(pattern, paste0(uri, "!"), perl = TRUE))[[1L]]
  if (!length(match)) return(NULL)
  stats::setNames(lapply(match[-1L], utils::URLdecode), keys)
}
