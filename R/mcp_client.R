#' MCP client
#'
#' A synchronous client for stdio and HTTP. A connection owns its transport.
#' Use `close()` to release it. List operations follow all pages.
#' @export
McpClient <- R6::R6Class("McpClient",
  public = list(
    #' @field process Local server process, or NULL on HTTP.
    process = NULL,
    #' @field server_info Peer implementation metadata.
    server_info = NULL,
    #' @field instructions Optional server-provided usage instructions.
    instructions = NULL,
    #' @field capabilities Server capabilities.
    capabilities = NULL,
    #' @field protocol_version Selected MCP revision.
    protocol_version = NULL,
    #' @field sampling_handler Explicit opt-in handler for model requests.
    sampling_handler = NULL,
    #' @field timeout Per-request time limit in seconds.
    timeout = NULL,

    #' @description Connect and negotiate with a local process or a transport.
    #' @param command Executable to start. Only run trusted programs.
    #' @param args Character vector of command arguments.
    #' @param env Explicit environment overrides, as a named character vector.
    #' @param sampling_handler Optional [mcp_sampling_handler()] or custom callback.
    #' @param inherit_env Use the parent environment with known credentials stripped.
    #'   The default passes a minimal allowlist and `env`.
    #' @param protocol_version `"auto"` probes for modern MCP and falls back to the
    #'   initialize handshake. A dated revision pins the protocol.
    #' @param timeout Time limit for each request in seconds.
    #' @param elicitation_handler Optional function taking elicitation parameters
    #'   and returning a list with `action` and optionally `content`. Obtain user
    #'   approval before accepting any request.
    #' @param roots_handler Optional function taking request parameters and returning
    #'   a named list with `roots`. Only include paths approved by the user.
    #' @param on_notification Optional callback receiving a notification message.
    #' @param on_progress Optional callback receiving progress parameters.
    #' @param transport Internal transport, used by the HTTP factories.
    initialize = function(command, args = character(), env = NULL,
                          sampling_handler = NULL, inherit_env = FALSE,
                          protocol_version = "auto", timeout = 60,
                          elicitation_handler = NULL, roots_handler = NULL,
                          on_notification = NULL, on_progress = NULL,
                          transport = NULL) {
      self$timeout <- mcp_check_timeout(timeout)
      private$handlers <- list("sampling/createMessage" = sampling_handler,
                               "elicitation/create" = elicitation_handler,
                               "roots/list" = roots_handler)
      for (fn in c(private$handlers, list(on_notification, on_progress))) {
        if (!is.null(fn) && !is.function(fn)) stop("Handlers must be functions or NULL")
      }
      if (!mcp_string(protocol_version) || !protocol_version %in% c("auto", mcp_versions)) {
        stop("Unsupported MCP protocol version")
      }
      self$sampling_handler <- sampling_handler
      private$caps <- mcp_capabilities(sampling_handler, elicitation_handler, roots_handler)
      private$notify <- on_notification
      private$progress <- on_progress
      private$info <- list(name = "aisdk.mcp", version = as.character(utils::packageVersion("aisdk.mcp")))
      private$tr <- transport %||% mcp_stdio(command, args, env, inherit_env)
      if (identical(private$tr$type, "http")) private$info$name <- "r-ai-sdk-http"
      ok <- FALSE
      on.exit(if (!ok) try(self$close(), silent = TRUE))
      self$process <- private$tr$process
      private$connect(protocol_version)
      ok <- TRUE
      invisible(self)
    },

    #' @description Fetch modern server metadata and update capabilities.
    discover = function() {
      if (self$protocol_version != mcp_modern) stop("Discovery requires modern MCP")
      result <- self$request("server/discover")
      private$record_discovery(result)
      result
    },

    #' @description List available tools and retain their unmodified schemas.
    list_tools = function() {
      tools <- private$pages("tools/list", "tools")
      private$definitions <- list()
      private$invalid <- character()
      if (private$tr$type == "http" && identical(self$protocol_version, mcp_modern)) {
        tools <- Filter(function(entry) tryCatch({
          mcp_header_map(entry$inputSchema)
          TRUE
        }, error = function(e) {
          private$invalid <- c(private$invalid, entry$name)
          warning("Skipping invalid MCP tool ", entry$name, ": ", conditionMessage(e))
          FALSE
        }), tools)
      }
      for (entry in tools) {
        mcp_require(mcp_nonempty(entry$name), "Missing tool name")
        private$definitions[[entry$name]] <- entry
      }
      tools
    },

    #' @description Call a tool and return the complete MCP result.
    #' @param name Name of tool.
    #' @param arguments Named list of arguments.
    #' @param timeout Request time limit in seconds, including any input rounds.
    #' @param error_on_failure Raise `mcp_tool_error` on a tool failure.
    #'   Set FALSE to inspect the raw `isError` result.
    call_tool = function(name, arguments = list(), timeout = self$timeout, error_on_failure = TRUE) {
      deadline <- mcp_now() + mcp_check_timeout(timeout)
      result <- tryCatch(self$start_task(name, arguments, timeout),
        mcp_rpc_error = function(e) mcp_fail(e$code, paste("MCP tool error:", conditionMessage(e)), e$data))
      if (identical(result$resultType, "task")) {
        task_id <- result$taskId
        abort_task <- function(e) {
          try(self$cancel_task(task_id), silent = TRUE)
          stop(e)
        }
        result <- tryCatch(self$wait_task(task_id, mcp_remaining(deadline)),
                           mcp_timeout = abort_task, interrupt = abort_task)
      }
      if (isTRUE(result$isError) && isTRUE(error_on_failure)) {
        rlang::abort(mcp_tool_error_message(result), class = "mcp_tool_error", result = result)
      }
      def <- private$definitions[[name]]
      if (!isTRUE(result$isError) && !is.null(def$outputSchema)) {
        if (!"structuredContent" %in% names(result)) stop("Tool omitted its declared structured output")
        mcp_validate(result$structuredContent, def$outputSchema, "tool output")
      }
      result
    },

    #' @description Extract structuredContent or parse the text of a tool response.
    #' @param name Tool name.
    #' @param arguments Named tool arguments.
    call_tool_data = function(name, arguments = list()) {
      mcp_tool_payload(self$call_tool(name, arguments))
    },

    #' @description Invoke a tool without waiting for background completion.
    #'   The server chooses between a task handle and an immediate tool result.
    #' @param name Tool name.
    #' @param arguments Named tool arguments.
    #' @param timeout Request time limit in seconds.
    start_task = function(name, arguments = list(), timeout = self$timeout) {
      if (!mcp_nonempty(name)) stop("Missing tool name")
      if (private$tr$type == "http" && identical(self$protocol_version, mcp_modern) &&
          is.null(private$definitions[[name]])) self$list_tools()
      if (name %in% private$invalid) stop("Invalid MCP tool header annotations")
      self$request("tools/call", list(name = name, arguments = mcp_object(arguments)),
                   timeout = timeout)
    },

    #' @description Retrieve task status and any pending requests, result or error.
    #' @param task_id Task identifier.
    #' @param timeout Request time limit in seconds.
    get_task = function(task_id, timeout = self$timeout) {
      value <- self$request("tasks/get", list(taskId = task_id), timeout)
      if (!identical(value$taskId, task_id)) stop("Task identifier mismatch")
      value
    },

    #' @description Answer some or all pending task input requests.
    #' @param task_id Task identifier.
    #' @param responses Named list keyed by input request identifier.
    #' @param timeout Request time limit in seconds.
    update_task = function(task_id, responses, timeout = self$timeout) {
      self$request("tasks/update", list(taskId = task_id, inputResponses = mcp_object(responses)), timeout)
    },

    #' @description Request cancellation of background work.
    #' @param task_id Task identifier.
    cancel_task = function(task_id) self$request("tasks/cancel", list(taskId = task_id)),

    #' @description Poll a task until completion, dispatching requests to the configured
    #'   handlers. A timeout leaves the task available for later polling or cancellation.
    #' @param task_id Task identifier.
    #' @param timeout Overall time limit in seconds.
    wait_task = function(task_id, timeout = self$timeout) {
      deadline <- mcp_now() + mcp_check_timeout(timeout)
      answered <- character()
      repeat {
        task <- self$get_task(task_id, mcp_remaining(deadline))
        status <- task$status
        if (identical(status, "completed")) {
          if (!mcp_is_object(task$result)) stop("Invalid completed task result")
          return(task$result)
        }
        if (identical(status, "failed")) mcp_unwrap(list(error = task$error))
        if (identical(status, "cancelled")) rlang::abort("Task cancelled", class = "mcp_cancelled")
        if (identical(status, "input_required")) {
          inputs <- mcp_object(task$inputRequests)
          if (!length(inputs)) stop("Missing task input requests")
          pending <- setdiff(names(inputs), answered)
          if (length(pending)) {
            responses <- lapply(inputs[pending], mcp_input_response, handlers = private$handlers)
            self$update_task(task_id, responses, mcp_remaining(deadline))
            answered <- c(answered, pending)
          }
        } else if (!identical(status, "working")) stop("Unknown task status")
        delay <- task$pollIntervalMs %||% 200L
        if (!is.numeric(delay) || !mcp_id(delay) || delay <= 0) stop("Invalid task poll interval")
        Sys.sleep(min(delay / 1000, mcp_remaining(deadline)))
      }
    },

    #' @description List skill manifests without reading any skill file.
    list_skills = function() {
      private$skill_capability()
      entries <- private$pages("skills/list", "skills")
      for (entry in entries) mcp_skill_check(entry)
      entries
    },

    #' @description Retrieve an individual skill manifest without loading it.
    #' @param uri URI of the skill's `SKILL.md`.
    get_skill = function(uri) {
      private$skill_capability()
      result <- self$request("skills/get", list(uri = uri))
      if (!identical(result$skill$uri, uri)) stop("Unexpected skill URI")
      mcp_skill_check(result$skill)
      result$skill
    },

    #' @description List a resource directory when advertised by the server.
    #' @param uri Directory URI without a trailing slash.
    read_directory = function(uri) {
      if (!isTRUE(private$skill_capability()$directoryRead)) stop("Directory reads unavailable")
      private$pages("resources/directory/read", "resources", list(uri = uri))
    },

    #' @description Read one approved skill file as text or raw bytes. Verify
    #'   its size and digest and compare the manifest frontmatter when loading
    #'   `SKILL.md`. Treat returned content as untrusted data.
    #' @param entry Skill manifest from this server's `list_skills` or `get_skill`.
    #' @param uri Listed file URI. Defaults to the manifest.
    #' @param allow_dynamic Explicitly accept a dynamic manifest without file digests.
    read_skill = function(entry, uri = entry$uri, allow_dynamic = FALSE) {
      mcp_skill_read(self, entry, uri, allow_dynamic)
    },

    #' @description List resources.
    list_resources = function() private$pages("resources/list", "resources"),

    #' @description List resource templates.
    list_resource_templates = function() private$pages("resources/templates/list", "resourceTemplates"),

    #' @description Read a resource.
    #' @param uri Resource URI.
    read_resource = function(uri) self$request("resources/read", list(uri = uri)),

    #' @description List prompts.
    list_prompts = function() private$pages("prompts/list", "prompts"),

    #' @description Render a prompt.
    #' @param name Prompt name.
    #' @param arguments Named list of string values.
    get_prompt = function(name, arguments = list()) {
      self$request("prompts/get", list(name = name, arguments = mcp_object(arguments)))
    },

    #' @description Request argument completions for a prompt or resource template.
    #' @param ref Reference with type and name or URI.
    #' @param argument A list with name and value.
    #' @param context Optional completion context.
    complete = function(ref, argument, context = NULL) {
      params <- list(ref = ref, argument = argument)
      params$context <- context
      self$request("completion/complete", params)
    },

    #' @description Subscribe to resource changes. On modern peers also accepts list filters.
    #' @param uri Optional resource URI.
    #' @param notifications Modern subscription filters.
    subscribe = function(uri = NULL, notifications = list()) {
      if (self$protocol_version != mcp_modern) {
        if (!is.null(private$tr$listen)) private$tr$listen()
        return(self$request("resources/subscribe", list(uri = uri)))
      }
      if (!is.null(uri)) notifications$resourceSubscriptions <- as.list(uri)
      result <- self$request("subscriptions/listen", list(notifications = mcp_object(notifications)))
      result[["_meta"]][[mcp_subscription_key]]
    },

    #' @description Remove a subscription.
    #' @param id Modern subscription id or legacy resource URI.
    unsubscribe = function(id) {
      if (self$protocol_version == mcp_modern) return(self$cancel(id))
      self$request("resources/unsubscribe", list(uri = id))
    },

    #' @description Dispatch a pending server notification while otherwise idle.
    #' @param timeout Maximum seconds to wait.
    poll = function(timeout = 1) {
      deadline <- mcp_now() + mcp_check_timeout(timeout)
      tryCatch({
        private$tr$poll(function(msg) private$dispatch(msg, NULL, deadline), deadline)
        TRUE
      }, mcp_timeout = function(e) FALSE)
    },

    #' @description Cancel the active request or a subscription.
    #' @param id Request identifier, by default the current request.
    #' @param reason Human-readable explanation.
    cancel = function(id = NULL, reason = "Client cancelled") {
      id <- id %||% private$active
      if (is.null(id)) return(invisible(FALSE))
      if (mcp_same_id(private$active, id)) private$cancelled <- TRUE
      private$tr$cancel(id, reason)
      invisible(TRUE)
    },

    #' @description Issue an MCP request. The result excludes the JSON-RPC envelope.
    #' @param method RPC method.
    #' @param params Named list of request parameters.
    #' @param timeout Time limit in seconds.
    request = function(method, params = list(), timeout = self$timeout) {
      if (!self$is_alive()) rlang::abort("MCP connection is closed", class = "mcp_closed_error")
      if (!mcp_nonempty(method)) stop("Missing method")
      if (!is.null(private$active)) stop("An MCP request is already in progress")
      deadline <- mcp_now() + mcp_check_timeout(timeout)
      params <- mcp_object(params)
      original <- params
      for (round in seq_len(16L)) {
        result <- mcp_unwrap(private$exchange(method, params, deadline))
        if (is.null(result$resultType) || identical(result$resultType, "complete")) return(result)
        if (identical(result$resultType, "task") && method == "tools/call" &&
            self$protocol_version == mcp_modern && mcp_nonempty(result$taskId)) return(result)
        if (!identical(result$resultType, "input_required") ||
            !method %in% c("tools/call", "resources/read", "prompts/get")) {
          stop("Unexpected MCP result type")
        }
        if (!is.null(result$requestState) && !mcp_string(result$requestState)) {
          stop("Invalid MCP input state")
        }
        if (!is.null(result$inputRequests) && !mcp_is_object(result$inputRequests)) {
          stop("Invalid MCP input requests")
        }
        inputs <- mcp_object(result$inputRequests)
        if (!length(inputs) && is.null(result$requestState)) stop("Empty MCP input request")
        answers <- lapply(inputs, mcp_input_response, handlers = private$handlers)
        params <- original
        params$requestState <- result$requestState
        if (length(answers)) params$inputResponses <- answers
        if (!length(inputs)) Sys.sleep(min(0.1 * round, mcp_remaining(deadline)))
      }
      stop("MCP input round limit exceeded")
    },

    #' @description Whether the transport is open.
    is_alive = function() !is.null(private$tr) && private$tr$alive(),

    #' @description Release connections and stop the owned process.
    close = function() {
      if (!is.null(private$tr)) private$tr$close()
      invisible(self)
    },

    #' @description Convert tools to aisdk tools. Rich results retain their full payload.
    as_sdk_tools = function() mcp_sdk_tools(self, self$list_tools())
  ),

  private = list(
    tr = NULL, info = NULL, caps = NULL, handlers = NULL,
    progress = NULL, notify = NULL, definitions = list(), invalid = character(),
    serial = 0L, active = NULL, cancelled = FALSE, progress_token = NULL,

    record_discovery = function(result) {
      if (!mcp_modern %in% result$supportedVersions || !mcp_is_object(result$capabilities)) {
        stop("Invalid server/discover result")
      }
      self$server_info <- result[["_meta"]][[mcp_server_key]]
      self$capabilities <- result$capabilities
      self$instructions <- result$instructions
    },

    connect = function(version) {
      auto <- identical(version, "auto")
      if (identical(version, mcp_modern)) {
        self$protocol_version <- version
        self$capabilities <- mcp_object()
        return(invisible(NULL))
      }
      if (auto) {
        self$protocol_version <- mcp_modern
        probe <- tryCatch({
          probe_timeout <- if (private$tr$type == "stdio") min(3, self$timeout) else self$timeout
          private$exchange("server/discover", mcp_object(), mcp_now() + probe_timeout)
        }, mcp_timeout = function(e) {
          if (private$tr$type != "stdio") stop(e)
          NULL
        }, mcp_closed = function(e) {
          if (private$tr$type != "stdio") stop(e)
          private$tr$start()
          self$process <- private$tr$process
          NULL
        })
        if (!is.null(probe) && is.null(probe$error)) {
          result <- mcp_unwrap(probe)
          private$record_discovery(result)
          return(invisible(NULL))
        }
        if (isTRUE(probe$error$code %in% c(-32020L, -32021L))) mcp_unwrap(probe)
        if (isTRUE(probe$error$code == -32022L)) {
          common <- intersect(mcp_versions, unlist(probe$error$data$supported))
          if (!length(common)) mcp_unwrap(probe)
          if (common[1] == mcp_modern) {
            self$discover()
            return(invisible(NULL))
          }
          version <- common[[1L]]
        }
      }
      self$protocol_version <- if (version == "auto") mcp_legacy_versions[[1L]] else version
      params <- mcp_initialize_request(private$info, private$caps, version = self$protocol_version)$params
      init <- self$request("initialize", params)
      if (!mcp_string(init$protocolVersion) || !init$protocolVersion %in% mcp_legacy_versions ||
          (!auto && !identical(version, init$protocolVersion))) {
        stop("Incompatible MCP protocol version returned by initialize")
      }
      if (!mcp_is_object(init$capabilities) || !mcp_is_object(init$serverInfo)) {
        stop("Invalid initialize result")
      }
      self$protocol_version <- init$protocolVersion
      self$server_info <- init$serverInfo
      self$capabilities <- init$capabilities
      self$instructions <- init$instructions
      private$tr$version <- self$protocol_version
      private$tr$send(mcp_initialized_notification(), mcp_now() + self$timeout)
      if ((length(private$caps) || !is.null(private$notify)) && !is.null(private$tr$listen)) {
        private$tr$listen()
      }
    },

    exchange = function(method, params, deadline) {
      private$serial <- private$serial + 1L
      id <- private$serial
      private$active <- id
      private$cancelled <- FALSE
      on.exit({
        private$active <- NULL
        private$progress_token <- NULL
        private$cancelled <- FALSE
      })
      meta <- params[["_meta"]] %||% mcp_object()
      headers <- list()
      if (self$protocol_version == mcp_modern) {
        capabilities <- private$caps
        if (method %in% c("tools/call", "tasks/get", "tasks/update", "tasks/cancel") ||
            (method == "subscriptions/listen" && !is.null(params$notifications$taskIds))) {
          capabilities$extensions[[mcp_tasks_key]] <- mcp_object()
        }
        fields <- mcp_meta(capabilities, private$info)
        meta[names(fields)] <- fields
        if (method == "tools/call" && private$tr$type == "http") {
          if (!mcp_nonempty(params$name)) stop("Missing tool name")
          if (params$name %in% private$invalid) stop("Invalid MCP tool header annotations")
          def <- private$definitions[[params$name]]
          headers <- mcp_custom_headers(def$inputSchema, params$arguments)
        }
      }
      if (!is.null(private$progress) && !method %in% c("initialize", "server/discover")) {
        private$progress_token <- meta$progressToken %||% id
        meta$progressToken <- private$progress_token
      }
      if (length(meta)) params[["_meta"]] <- meta
      msg <- jsonrpc_request(method, params, id)
      dispatch <- function(x) private$dispatch(x, id, deadline)
      tryCatch(private$tr$exchange(msg, dispatch, deadline, headers),
        interrupt = function(e) {
          try(self$cancel(id, "User interrupt"), silent = TRUE)
          stop(e)
        },
        mcp_timeout = function(e) {
          if (!method %in% c("initialize", "server/discover")) {
            try(self$cancel(id, "Request timeout"), silent = TRUE)
          }
          stop(e)
        }
      )
    },

    dispatch = function(msg, id, deadline) {
      if (!mcp_is_object(msg) || !identical(msg[["jsonrpc"]], "2.0")) stop("Invalid JSON-RPC version")
      if ("method" %in% names(msg)) {
        if (!mcp_nonempty(msg[["method"]]) ||
            ("params" %in% names(msg) && !mcp_is_object(msg[["params"]]))) {
          stop("Invalid JSON-RPC request")
        }
        if ("id" %in% names(msg)) {
          if (!mcp_id(msg[["id"]])) stop("Invalid JSON-RPC request id")
          if (self$protocol_version == mcp_modern) stop("Unexpected reverse request")
          private$tr$send(mcp_response_for(msg, private$handlers), deadline)
        } else {
          if (identical(msg$method, "notifications/tools/list_changed")) private$definitions <- list()
          if (identical(msg$method, "notifications/progress") &&
              !is.null(private$progress) &&
              mcp_same_id(private$progress_token, msg$params$progressToken)) {
            private$progress(msg$params)
          }
          if (!is.null(private$notify)) private$notify(msg)
          if (identical(msg$method, "notifications/subscriptions/acknowledged") &&
              mcp_same_id(msg$params[["_meta"]][[mcp_subscription_key]], id)) {
            return(jsonrpc_response(msg$params, id))
          }
        }
        if (private$cancelled) rlang::abort("MCP request cancelled", class = "mcp_cancelled")
        return(NULL)
      }
      # Never consume a delayed response to a previous (possibly timed-out) call.
      if (!mcp_same_id(msg[["id"]], id)) return(NULL)
      if (is.null(msg[["result"]]) == is.null(msg[["error"]])) stop("Invalid JSON-RPC response")
      msg
    },

    skill_capability = function() {
      if (is.null(self$capabilities$extensions[[mcp_skills_key]]) &&
          self$protocol_version == mcp_modern) self$discover()
      settings <- self$capabilities$extensions[[mcp_skills_key]]
      if (!mcp_is_object(settings)) stop("Server did not advertise Skills")
      settings
    },

    pages = function(method, field, params = mcp_object()) {
      entries <- list()
      seen <- character()
      repeat {
        result <- self$request(method, params)
        if (!mcp_array(result[[field]])) stop("Invalid ", field, " list")
        entries <- c(entries, result[[field]])
        cursor <- result$nextCursor
        if (is.null(cursor)) break
        if (!mcp_string(cursor) || cursor %in% seen || length(seen) >= 10000L) {
          stop("Invalid or repeated MCP pagination cursor")
        }
        seen <- c(seen, cursor)
        params$cursor <- cursor
      }
      entries %||% list()
    }
  )
)

#' Connect to a local MCP server over stdio
#'
#' @param command Executable to start. Only run trusted programs.
#' @param args Character vector of command arguments.
#' @param env Explicit environment overrides, as a named character vector.
#' @param sampling_handler Optional [mcp_sampling_handler()] or custom callback.
#' @param inherit_env Use the parent environment with known credentials stripped.
#'   The default passes a minimal allowlist and `env`.
#' @param protocol_version `"auto"` probes for modern MCP and falls back to the
#'   initialize handshake. A dated revision pins the protocol.
#' @param timeout Time limit for each request in seconds.
#' @param elicitation_handler Optional function taking elicitation parameters
#'   and returning a list with `action` and optionally `content`. Obtain user
#'   approval before accepting any request.
#' @param roots_handler Optional function taking request parameters and returning
#'   a named list with `roots`. Only include paths approved by the user.
#' @param on_notification Optional callback receiving a notification message.
#' @param on_progress Optional callback receiving progress parameters.
#' @return A connected [McpClient]. Call its `close()` method after use.
#' @export
create_mcp_client <- function(command, args = character(), env = NULL,
                              sampling_handler = NULL, inherit_env = FALSE,
                              protocol_version = "auto", timeout = 60,
                              elicitation_handler = NULL, roots_handler = NULL,
                              on_notification = NULL, on_progress = NULL) {
  McpClient$new(command, args, env, sampling_handler, inherit_env, protocol_version,
                timeout, elicitation_handler, roots_handler, on_notification, on_progress)
}
