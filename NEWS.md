# aisdk.mcp (development version)

* Delegation receipts can report the number of calls reserved for
  writing and verification, plus the first draft and review positions.
  The receipt exposes no extra text or reviewer output.
* `mcp_team_server(reviews = ...)` makes fresh, caller-scoped delivery
  policies. Only a confirmed report can produce a checked receipt. Review
  calls count toward the total and coverage never counts as a claim.
* Delegation can require host-side evidence checks before releasing a
  result. Clients can reject unchecked receipts with `require_checked = TRUE`.
* Added `mcp_team_server()` and `mcp_delegate_tool()` for scoped agent
  delegation, caller-specific retry receipts and bounded results. This
  requires an aisdk build with `Agent$run_isolated()`.
* MCP tool adapters remove the local R session environment from wire arguments
  and default to no onward delegation.
* Added Streamable HTTP clients and servers, OAuth authorization code flow,
  modern discovery and per-request metadata, multi-round input requests,
  and legacy session negotiation. Serving HTTP requires Node.js 18 or newer.
* Fixed stdio on Rscript, legacy SSE delivery, empty JSON objects, numeric
  precision, request matching, pagination and routing of duplicate tool names.
* Added R function tools, JSON Schema validation, structured and media
  results, prompts, templates, completions, subscriptions, progress and
  cooperative cancellation.
* The aisdk adapter now reports tool errors as `mcp_tool_error` conditions
  and retains rich results. Unknown tool names return JSON-RPC error -32602.
* Added Tasks with background workers, polling, partial input, cancellation
  and status subscriptions. Added Skills with paginated directory reads,
  on-demand file access and manifest verification.
* Added OAuth client credentials, federated workload JWTs, enterprise ID-JAG
  exchange, DPoP proofs and nonce handling. A single-resource authorization
  server supports public clients with PKCE and host-managed consent.
* Added official client, server and authorization server conformance fixtures
  and interoperability checks with the Python and TypeScript SDKs. The
  runner verifies extensions, unscored scenarios and every applicable revision.
* Added session-bound SSE polling for selected tools on 2025-11-25 servers
  and fixed cleanup of closed sessions and disconnected streams.
* A local (stdio) MCP server no longer inherits
  this R session's full environment. Previously `McpClient` started the server
  with every environment variable — including `OPENAI_API_KEY`,
  `ANTHROPIC_API_KEY`, `GITHUB_TOKEN`, etc. — exposing your model keys to a
  third-party process. By default the server now receives only a minimal set of
  non-secret system variables plus whatever you pass in `env`. Share exactly
  what a server needs via `env`, or pass `inherit_env = TRUE`
  (`create_mcp_client()` / `McpClient$new()`) to inherit the parent environment
  with recognised credentials still stripped.
* Added MCP sampling. Register `sampling_handler` (see
  `mcp_sampling_handler()`) so a server can ask the client to run a generation
  on its behalf without holding API keys.

# aisdk.mcp 0.1.4

* `McpServer$listen()` reads the process standard input. It read `stdin()`,
  which under `Rscript` (a script file or `-e`) is R's console and returns
  end-of-file at once: a server launched by an MCP client exited before reading
  a single request. It now opens `file("stdin")` once, and takes an optional
  `input` connection.
* Tool calls run with R's standard output diverted. stdout is the protocol
  channel, so anything a tool printed (`print()`, `cat()`, a package's progress
  lines) arrived between JSON-RPC messages and a conforming client dropped the
  stream. What a tool prints is returned as an extra text item instead.
  Output written by child processes straight to file descriptor 1 is not
  covered; route it through R or to stderr.
* `ping` is answered with an empty result, as the protocol requires; it used to
  get "Method not found".
* `initialize` answers with the protocol version the client asked for when the
  server speaks it (2024-11-05, 2025-03-26, 2025-06-18), otherwise the newest.
* A tool returning a character vector comes back as one newline-joined text,
  not a deparsed `c(...)`.
* Tests: `test-mcp-server-stdio.R` drives a real `Rscript` server over pipes;
  `process_message()` alone skipped the transport, which is how the stdin bug
  went unnoticed.

# aisdk.mcp 0.1.3.001

* `create_mcp_server()` initialize reply: declared capabilities are now spec-
  conformant objects (`"tools":{}`, not `"tools":[]`) and undeclared ones are
  omitted instead of `null`. The old wire form made the official MCP SDK 2.x
  (as used by dsh) reject the whole reply with "expected object, received
  array", so MCP tools of every stdio `create_mcp_server()` server never
  reached clients that validate strictly.

# aisdk.mcp 0.1.3

* New `mcp_action()`: bind one tool into a data-first function. It reads the
  server's schema to decide which argument receives the value (`into`) and how a
  vector is written (`as`: JSON array, carriage-return string, or scalar), so a
  cross-server step reduces to `value |> act()`. Unknown tool names and
  ambiguous schemas fail when the action is built, not on first use.
* New `mcp_run()`: runs the code `mcp_intent()` wrote in its own environment,
  with the clients bound by name, and returns the named `list(...)` the code
  ends with. `mcp_intent()` now attaches the intent to the code, `mcp_run()`
  passes it to the results, and `mcp_explain()` uses it when no question is
  given, so a pipeline states the question once.
* `mcp_check()` now also enforces that contract (the code ends with a named
  list) and reports server tools called as bare functions.
* New `mcp_explain()`: the last step of a multi-source pipeline. Give it a named
  list of results and it writes a short interpretation that uses only the
  numbers in that material, in the language of the question.
* New `mcp_check()`: reads generated code without running it and reports calls
  that cannot work according to the servers' own schemas (unknown tool, unknown
  argument, missing required argument).
* New `mcp_intent()`: describe a pipeline in one sentence and get back R code
  that uses it, built only from the tools the servers actually advertise. The
  code is checked with `mcp_check()` before it is returned; if the check fails,
  the model gets one repair round with the exact problems quoted back, and
  anything left over is attached as `attr(code, "problems")`. The code is
  returned and never evaluated. `model = NULL` uses the aisdk default
  model, so no model argument is needed when one is configured. `context =`
  passes instructions (a package's typed functions, for instance) so the code
  prefers them over raw `mcp_action()` calls.
* New `create_mcp_http_client_for()`: one call for a public MCP server that
  needs no install and no key — `create_mcp_http_client_for("string")` returns
  a connected client for STRING, `"gpsadb"`, `"interpro"`, `"ols"` and `"gwas"`
  likewise (see `list_mcp_http_servers()`). Every entry was verified with a
  full handshake, and `mcp_http_server_name()` maps a client or URL back to its
  name. After connecting, the leading tool the registry expects is checked, so
  an endpoint that moved or was repurposed fails with
  `mcp_endpoint_changed_error` instead of answering with tools that mean
  something else; `validate_tools = FALSE` skips the extra request.
  `dev_docs/mcp-http-registry-survey.md` records which other databases were
  probed and why they are absent (PDBe, NCBI, UniProt, Ensembl, ... have no
  hosted endpoint).

# aisdk.mcp 0.1.2

* New `combine_mcp_tools()`: collect the tools of several MCP clients into one
  `tools=` list. Tool names are flat in a session, so each server's tools are
  prefixed with its own advertised name (`gpsadb__query_gene`), and duplicate
  names get a numeric suffix. With `prefix = FALSE` the names are kept as they
  are and duplicates raise an error instead of one server silently shadowing
  another.

# aisdk.mcp 0.1.1

* New **Streamable HTTP** transport: `create_mcp_http_client()` /
  `McpHttpClient`, for the MCP 2025-06-18 single-POST-endpoint style that most
  public MCP servers use. `create_mcp_sse_client()` only speaks the older
  HTTP+SSE transport and gets HTTP 405 from such servers.
* New `call_tool_data()` returns a tool payload as plain R data, preferring MCP
  `structuredContent` and falling back to the text block.
* `call_tool()` now raises a `mcp_tool_error` condition when a tool reports
  `isError: true`, carrying the server's message.
* Fix: a tool called with no arguments sent `"arguments": []`; it now sends
  `{}`, which strict servers require.

# aisdk.mcp 0.1.0

* First release. Adds Model Context Protocol (MCP) support for the
  `aisdk` toolkit: a client for connecting to and using tools from local
  (stdio) or remote (SSE) MCP servers, a server for exposing R functions
  as MCP tools, and discovery helpers.
