#' MCP server
#'
#' Register tools, resources and prompts, then call `listen()` or `listen_http()`.
#' Only expose operations and data appropriate for the caller. Callback output
#' is separated from the protocol stream.
#' @export
McpServer <- R6::R6Class("McpServer",
  public = list(
    #' @field name Server name.
    name = NULL,
    #' @field version Server version.
    version = NULL,
    #' @field tools Registered aisdk tools.
    tools = list(),
    #' @field resources Registered resources.
    resources = list(),
    #' @field prompts Registered prompts.
    prompts = list(),
    #' @field templates Registered resource templates.
    templates = list(),
    #' @field definitions Tool definitions in MCP format.
    definitions = list(),

    #' @description Create a server with no exposed operations.
    #' @param name Server name.
    #' @param version Server implementation version.
    #' @param page_size Maximum number of entries per list response.
    #' @param ttl_ms Freshness hint in milliseconds for cacheable modern responses.
    #' @param instructions Optional usage instructions for clients.
    initialize = function(name = "r-mcp-server", version = "0.1.0",
                          page_size = Inf, ttl_ms = 0, instructions = NULL) {
      stopifnot(mcp_nonempty(name), mcp_nonempty(version), is.numeric(page_size),
                length(page_size) == 1L, page_size >= 1, floor(page_size) == page_size,
                is.numeric(ttl_ms), length(ttl_ms) == 1L, is.finite(ttl_ms), ttl_ms >= 0)
      self$name <- name
      self$version <- version
      private$page_size <- page_size
      private$ttl_ms <- ttl_ms
      private$instructions <- instructions
      private$tasks <- new.env(parent = emptyenv())
      private$key <- sodium::random(32)
      private$local <- mcp_peer(strict = FALSE)
    },

    #' @description Register an aisdk tool or R function. Supply a schema explicitly
    #'   for functions whose parameter types cannot be inferred.
    #' @param tool Tool object or R function.
    #' @param name Required for R functions.
    #' @param description Optional tool description.
    #' @param parameters An aisdk schema or plain JSON Schema object.
    #' @param output_schema Optional schema for structuredContent.
    #' @param annotations Optional MCP tool annotations.
    #' @param task_support Allow [mcp_task()] plans. Required tools reject
    #'   clients lacking the Tasks extension before executing the handler.
    add_tool = function(tool, name = NULL, description = NULL, parameters = NULL,
                        output_schema = NULL, annotations = NULL,
                        task_support = c("forbidden", "optional", "required")) {
      task_support <- match.arg(task_support)
      if (is.function(tool)) {
        if (!mcp_nonempty(name)) stop("Supply a name for the R function")
        if (is.null(parameters)) {
          parameters <- if (length(formals(tool))) aisdk::create_schema_from_func(tool) else
            aisdk::z_empty_object()
        }
        if (!inherits(parameters, "z_schema")) {
          parameters <- structure(parameters, class = c("z_schema", "z_object", "list"))
        }
        tool <- aisdk::tool(name, description %||% name, parameters, tool)
      }
      if (!inherits(tool, "Tool")) stop("tool must be a Tool object or function")
      def <- list(name = tool$name, description = tool$description,
                  inputSchema = mcp_schema(tool$parameters))
      if (!identical(def$inputSchema$type, "object")) stop("Tool input must be an object schema")
      mcp_check_schema(def$inputSchema)
      mcp_header_map(def$inputSchema)
      if (!is.null(output_schema)) {
        def$outputSchema <- mcp_schema(output_schema)
        mcp_check_schema(def$outputSchema)
      }
      def$annotations <- annotations
      private$modes[[def$name]] <- task_support
      self$tools[[def$name]] <- tool
      self$definitions[[def$name]] <- def
      mcp_notify_peers(private$peers, "tools")
      invisible(self)
    },

    #' @description Register a resource returning text, JSON-compatible data or raw bytes.
    #' @param uri Resource URI.
    #' @param name Resource name.
    #' @param description Resource description.
    #' @param mime_type MIME type.
    #' @param read_fn Zero-argument reader.
    add_resource = function(uri, name, description = "", mime_type = "text/plain", read_fn) {
      stopifnot(mcp_nonempty(uri), mcp_nonempty(name), is.function(read_fn))
      self$resources[[uri]] <- list(uri = uri, name = name, description = description,
                                   mimeType = mime_type, read_fn = read_fn)
      mcp_notify_peers(private$peers, "resources")
      invisible(self)
    },

    #' @description Publish a static skill and its resources. No files are executed.
    #' @param files Named list of relative paths to text or raw bytes, including
    #'   a text `SKILL.md` with YAML name and description.
    #' @param prefix Optional organizational path preceding the skill name.
    add_skill = function(files, prefix = NULL) {
      bundle <- mcp_skill_files(files, prefix)
      if (length(intersect(names(self$resources), names(bundle$resources))) ||
          length(intersect(names(private$directories), names(bundle$directories)))) {
        stop("Skill conflicts with existing resources")
      }
      self$resources <- c(self$resources, bundle$resources)
      private$skills[[bundle$entry$uri]] <- bundle$entry
      private$directories <- c(private$directories, bundle$directories)
      mcp_notify_peers(private$peers, "resources")
      invisible(self)
    },

    #' @description Register a URI template with simple path variables.
    #' @param uri_template URI such as `data://table/{id}`.
    #' @param name Resource name.
    #' @param read_fn Function of a named list of decoded path variables.
    #' @param description Resource description.
    #' @param mime_type MIME type.
    add_resource_template = function(uri_template, name, read_fn, description = "",
                                     mime_type = "text/plain") {
      stopifnot(mcp_nonempty(uri_template), is.function(read_fn))
      self$templates[[uri_template]] <- list(uriTemplate = uri_template, name = name,
        description = description, mimeType = mime_type, read_fn = read_fn)
      mcp_notify_peers(private$peers, "resources")
      invisible(self)
    },

    #' @description Notify subscribers after a resource changes.
    #' @param uri Updated resource URI.
    resource_updated = function(uri) mcp_notify_peers(private$peers, "updated", uri),

    #' @description Register a prompt.
    #' @param name Prompt name.
    #' @param render Function taking a named list and returning text or a list of prompt messages.
    #' @param arguments List of argument descriptors with name, description and required.
    #' @param description Description of this prompt.
    add_prompt = function(name, render, arguments = list(), description = "") {
      stopifnot(mcp_nonempty(name), is.function(render), is.list(arguments))
      self$prompts[[name]] <- list(name = name, description = description,
                                   arguments = unname(arguments), render = render)
      mcp_notify_peers(private$peers, "prompts")
      invisible(self)
    },

    #' @description Register an argument completion function.
    #' @param fn Function of ref, argument, context returning a character vector.
    set_completion = function(fn) {
      stopifnot(is.function(fn))
      private$completion <- fn
      invisible(self)
    },

    #' @description Send progress and check for cancellation during a tool call.
    #' @param progress Increasing progress number.
    #' @param total Optional total.
    #' @param message Optional progress text.
    progress = function(progress, total = NULL, message = NULL) {
      mcp_server_progress(private$current, progress, total, message)
    },

    #' @description Check for cancellation during a long operation.
    checkpoint = function() mcp_checkpoint(private$current),

    #' @description Send a log notification if requested by the client.
    #' @param level MCP logging level.
    #' @param data JSON-compatible value.
    #' @param logger Optional logger name.
    log_message = function(level, data, logger = NULL) {
      mcp_server_log(private$current, match.arg(level, mcp_levels), data, logger)
    },

    #' @description Return the active client's declared capabilities.
    client_capabilities = function() private$current$caps,

    #' @description Return an opaque key for caller-scoped tool state. Bound
    #'   to the authenticated HTTP principal, the stdio connection or this
    #'   server's embedded caller. NULL for anonymous HTTP or outside a call.
    #'   Never use caller-supplied metadata as an identity.
    client_scope = function() {
      peer <- private$current$peer
      if (is.null(peer)) return(NULL)
      if (identical(peer, private$local) || isTRUE(peer$stdio)) {
        if (is.null(peer$scope)) peer$scope <- mcp_random_id()
        return(paste0("local-", peer$scope))
      }
      if (!mcp_nonempty(peer$principal)) return(NULL)
      paste0("http-", as.character(openssl::sha256(
        charToRaw(enc2utf8(peer$principal)), key = private$key
      )))
    },

    #' @description Collect client input. On modern peers the handler runs again
    #'   with authenticated continuation data. Do side effects only after all inputs.
    #' @param requests Named list of requests with method and params.
    #' @param require_state Keep the default for authenticated continuations.
    #'   FALSE also permits an initial request to supply validated client input
    #'   directly. Enable only for handlers accepting independent untrusted data.
    request_input = function(requests, require_state = TRUE) {
      mcp_server_input(private$current, requests, private$key, require_state)
    },

    #' @description Run the blocking stdio server until EOF.
    #' @param input Optional readable input connection. Defaults to process stdin.
    listen = function(input = NULL) {
      peer <- mcp_peer()
      peer$stdio <- TRUE
      private$peers$stdio <- peer
      on.exit({
        private$peers$stdio <- NULL
        mcp_tasks_clear(private$tasks)
      })
      mcp_serve_stdio(self, peer, private$tasks, input)
    },

    #' @description Serve Streamable HTTP, using the Node.js HTTP framing adapter.
    #' @param port TCP port number.
    #' @param host Bind address. Defaults to loopback.
    #' @param path MCP endpoint path.
    #' @param origins Allowed browser origins. By default reject foreign origins.
    #' @param authorize Function validating an access token and returning a principal
    #'   string, TRUE or FALSE for bearer tokens. For bound tokens return
    #'   `list(principal = user, jkt = thumbprint)` from verified token claims.
    #' @param dpop_url Public MCP endpoint URL. When configured, require a
    #'   DPoP-bound token on all requests and verify its proof and key binding.
    #' @param require_nonce Challenge DPoP proofs for a fresh resource nonce.
    #' @param resource_metadata Optional OAuth protected resource metadata list.
    #' @param max_bytes Maximum request size.
    #' @param poll_tools Optional tool names for 2025-11-25 SSE polling.
    #'   The client reconnects using Last-Event-ID to receive the result.
    listen_http = function(port = 8000L, host = "127.0.0.1", path = "/mcp",
                           origins = character(), authorize = NULL, resource_metadata = NULL,
                           max_bytes = 8 * 1024^2, dpop_url = NULL, poll_tools = character(),
                           require_nonce = FALSE) {
      private$peers <- new.env(parent = emptyenv())
      on.exit({
        private$peers <- list()
        mcp_tasks_clear(private$tasks)
      })
      mcp_serve_http(self, private$peers, host, port, path, origins,
                     authorize, resource_metadata, max_bytes, dpop_url, private$tasks, poll_tools, require_nonce)
    },

    #' @description Process one message, useful for embedding and testing.
    #' @param json_str JSON-RPC string.
    #' @param peer Optional per-connection transport context.
    process_message = function(json_str, peer = NULL) {
      peer <- peer %||% private$local
      msg <- tryCatch(jsonlite::parse_json(json_str, simplifyVector = FALSE),
                      error = function(e) e)
      if (inherits(msg, "error")) return(jsonrpc_error(-32700L, "Parse error"))
      if (!mcp_is_object(msg) || !identical(msg[["jsonrpc"]], "2.0") ||
          !mcp_nonempty(msg[["method"]]) || ("id" %in% names(msg) && !mcp_id(msg$id))) {
        return(jsonrpc_error(-32600L, "Invalid Request"))
      }
      if (!"params" %in% names(msg)) msg$params <- mcp_object()
      if (is.null(msg[["id"]])) {
        if (identical(msg$method, "notifications/initialized") && !is.null(peer$version)) {
          peer$ready <- TRUE
        }
        if (identical(msg$method, "notifications/cancelled") && mcp_is_object(msg$params)) {
          id <- msg$params$requestId
          if (mcp_same_id(id, private$current$msg$id)) private$current$cancelled <- TRUE
          if (mcp_id(id)) peer$subscriptions[[as.character(id)]] <- NULL
        }
        return(NULL)
      }
      if ("params" %in% names(msg) && !mcp_is_object(msg$params)) {
        return(jsonrpc_error(-32602L, "Expected an object for params", msg$id))
      }
      if (!is.null(msg$params[["_meta"]]) && !mcp_is_object(msg$params[["_meta"]])) {
        return(jsonrpc_error(-32602L, "Expected object metadata", msg$id))
      }
      ctx <- mcp_context(peer, msg)
      previous <- private$current
      private$current <- ctx
      on.exit(private$current <- previous)
      tryCatch({
        value <- tryCatch(private$route(ctx), mcp_input_required = function(e) e$result)
        if (ctx$cancelled || (isTRUE(peer$stream) && is.null(value))) return(NULL)
        if (ctx$modern) value <- mcp_result(value, msg$method, private$info(), private$ttl_ms)
        jsonrpc_response(value, msg$id)
      }, mcp_cancelled = function(e) NULL,
      mcp_rpc_error = function(e) jsonrpc_error(e$code, conditionMessage(e), msg$id, e$data),
      error = function(e) jsonrpc_error(-32603L, conditionMessage(e), msg$id))
    }
  ),
  private = list(
    tasks = NULL, modes = list(), skills = list(), directories = list(),
    key = NULL, current = NULL, local = NULL, completion = NULL,
    page_size = Inf, ttl_ms = 0, instructions = NULL, peers = list(),
    info = function() list(name = self$name, version = self$version),
    caps = function(modern) {
      caps <- mcp_object()
      caps$logging <- mcp_object()
      if (modern && any(unlist(private$modes) %in% c("required", "optional"))) {
        caps$extensions[[mcp_tasks_key]] <- mcp_object()
      }
      if (length(private$skills)) caps$extensions[[mcp_skills_key]] <- list(directoryRead = TRUE)
      if (length(self$tools)) caps$tools <- list(listChanged = TRUE)
      if (length(self$prompts)) caps$prompts <- list(listChanged = TRUE)
      if (length(self$resources) || length(self$templates)) {
        caps$resources <- list(subscribe = TRUE, listChanged = TRUE)
      }
      if (!is.null(private$completion)) caps$completions <- mcp_object()
      caps
    },

    route = function(ctx) {
      peer <- ctx$peer
      method <- ctx$msg$method
      p <- ctx$params
      mcp_tasks_tick(private$tasks, private$peers)
      if (ctx$modern) {
        if (!identical(ctx$version, mcp_modern)) {
          mcp_fail(-32022L, "Unsupported protocol version",
                   list(requested = ctx$version, supported = as.list(mcp_versions)))
        }
        mcp_require(mcp_is_object(ctx$caps), "Missing client capabilities")
        level <- ctx$meta[[mcp_level_key]]
        if (!is.null(level)) mcp_require(mcp_string(level) && level %in% mcp_levels, "Invalid log level")
        if (method == "server/discover") {
          result <- list(supportedVersions = as.list(mcp_versions), capabilities = private$caps(TRUE))
          result$instructions <- private$instructions
          return(result)
        }
        if (method %in% c("tasks/get", "tasks/cancel", "tasks/update")) {
          return(mcp_task_request(private$tasks, ctx, private$peers))
        }
        ctx$answers <- mcp_open_state(ctx, private$key)
      } else {
        if (method == "initialize") {
          mcp_require(mcp_string(p$protocolVersion), "Missing protocol version")
          if (!is.null(p$capabilities)) mcp_require(mcp_is_object(p$capabilities), "Invalid capabilities")
          if (peer$strict) {
            mcp_require(is.null(peer$version), "Already initialized")
            mcp_require(mcp_is_object(p$clientInfo) && mcp_string(p$clientInfo$name) &&
                        mcp_string(p$clientInfo$version), "Invalid client info")
          }
          peer$version <- if (p$protocolVersion %in% mcp_legacy_versions) p$protocolVersion else
            mcp_legacy_versions[[1L]]
          peer$caps <- p$capabilities %||% mcp_object()
          peer$subscriptions$legacy <- list(send = peer$send, filter = list(
            toolsListChanged = TRUE, resourcesListChanged = TRUE, promptsListChanged = TRUE))
          result <- list(protocolVersion = peer$version, capabilities = private$caps(FALSE),
                         serverInfo = private$info())
          result$instructions <- private$instructions
          return(result)
        }
        if (method == "ping") return(mcp_object())
        # Older stdio clients can issue the first call immediately after
        # initialize. Require the full handshake on current sessions.
        early_stdio <- isTRUE(peer$stdio) && !is.null(peer$version) &&
          peer$version %in% c("2024-11-05", "2025-03-26", "2025-06-18")
        if (peer$strict && !peer$ready && !early_stdio) mcp_invalid("Missing MCP metadata or initialization")
        if (method == "logging/setLevel") {
          mcp_require(p$level %in% mcp_levels, "Invalid log level")
          peer$level <- p$level
          return(mcp_object())
        }
      }
      page <- function(x, key) mcp_page(x, key, p$cursor, private$page_size)
      if (length(private$skills)) {
        if (method == "skills/list") return(page(private$skills, "skills"))
        if (method == "skills/get") {
          mcp_require(mcp_nonempty(p$uri) && !is.null(private$skills[[p$uri]]), "Unknown skill")
          return(list(skill = private$skills[[p$uri]]))
        }
        if (method == "resources/directory/read") {
          mcp_require(mcp_nonempty(p$uri) && !is.null(private$directories[[p$uri]]), "Unknown directory")
          return(page(private$directories[[p$uri]], "resources"))
        }
      }
      public_fields <- function(x) x[setdiff(names(x), c("read_fn", "render"))]
      switch(method,
        "tools/list" = page(self$definitions, "tools"),
        "tools/call" = mcp_run_tool(self, p, ctx, private$tasks, private$modes),
        "resources/list" = page(lapply(self$resources, public_fields), "resources"),
        "resources/templates/list" = page(lapply(self$templates, public_fields), "resourceTemplates"),
        "resources/read" = mcp_read_resource(self, p$uri, ctx$modern),
        "prompts/list" = page(lapply(self$prompts, public_fields), "prompts"),
        "prompts/get" = mcp_render_prompt(self, p),
        "resources/subscribe" = , "resources/unsubscribe" = , "subscriptions/listen" =
          mcp_subscribe(ctx),
        "completion/complete" = {
          if (is.null(private$completion)) mcp_fail(-32601L, "Completions unavailable")
          mcp_require(mcp_is_object(p$ref) && mcp_is_object(p$argument) &&
            mcp_nonempty(p$argument$name) && mcp_string(p$argument$value), "Invalid completion")
          values <- private$completion(p$ref, p$argument, p$context)
          list(completion = list(values = as.list(unname(utils::head(values, 100L))),
                                 total = length(values), hasMore = length(values) > 100L))
        },
        mcp_fail(-32601L, paste("Method not found:", method))
      )
    }
  )
)

#' Create an MCP server
#'
#' @param name Server name.
#' @param version Server implementation version.
#' @param page_size Maximum number of entries per list response.
#' @param ttl_ms Freshness hint in milliseconds for cacheable modern responses.
#' @param instructions Optional usage instructions for clients.
#' @return An [McpServer].
#' @export
#' @examples
#' server <- create_mcp_server("calculator")
#' numbers <- aisdk::z_object(x = aisdk::z_number(),
#'                            y = aisdk::z_number())
#' server$add_tool(function(x, y) x + y, "add", parameters = numbers)
create_mcp_server <- function(name = "r-mcp-server", version = "0.1.0",
                              page_size = Inf, ttl_ms = 0, instructions = NULL) {
  McpServer$new(name, version, page_size, ttl_ms, instructions)
}
