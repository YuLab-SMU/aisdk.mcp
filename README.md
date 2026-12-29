# aisdk.mcp

Use Model Context Protocol (MCP) servers from R or expose R functions, data
and prompts to MCP clients. The package connects to
[aisdk](https://github.com/YuLab-SMU/aisdk) through its public tool and
generation APIs.

## Run a local server

Install the development package with `pak::pak("YuLab-SMU/aisdk.mcp")`.
Save the following as `server.R`. This example exposes a fixed calculation
and a read-only resource.

```r
library(aisdk.mcp)
server <- create_mcp_server("analysis", page_size = 50)
numbers <- aisdk::z_object(x = aisdk::z_number(), y = aisdk::z_number())
server$add_tool(function(x, y) x + y, "add", parameters = numbers)
server$add_tool(function() head(iris, 3), "preview")
server$add_resource("data://iris/species", "Species",
  read_fn = function() paste(levels(iris$Species), collapse = ", "))
server$add_prompt("describe", function(p) paste("Describe", p$species),
  arguments = list(list(name = "species", required = TRUE)))
server$listen()
```

Start the client in a separate R session. It starts the server process and
owns its lifetime. Use `on.exit(client$close())` inside a function.

```r
library(aisdk.mcp)
libs <- paste(.libPaths(), collapse = .Platform$path.sep)
client <- create_mcp_client("Rscript", c("--vanilla", "server.R"),
                            env = c(R_LIBS = libs))
client$list_tools()
client$call_tool("add", list(x = 2, y = 3))$content[[1]]$text
client$call_tool("preview")$structuredContent$rows
client$read_resource("data://iris/species")
client$get_prompt("describe", list(species = "setosa"))
tools <- client$as_sdk_tools()
client$close()
```

Use `tools` in `aisdk::generate_text()` before closing the client. Use a
trusted command. The child inherits a small list of environment variables
by default. The example passes the current R library paths explicitly so the child
uses the same package installation. This does not sandbox filesystem access.

## Delegate a task from another MCP host

With a matching development build of aisdk, give the server a named subset
of trusted workers. Each call gets fresh R bindings, a separate history and
a fresh Responses cursor. The host fixes the worker models, instructions,
tool permissions and budgets. No manager or diagnostic tools are exposed.

```r
worker <- aisdk::create_agent("review", "Review one R function",
  system_prompt = "Identify concrete bugs. Suggest one small regression test.",
  model = "myprovider:review-model")
server <- aisdk.mcp::mcp_team_server(list(review = worker))
server$listen()
```

Replace the model ID with a configured one. An MCP client calls
`delegate_task` with these arguments.

```json
{"agent":"review","task":"Check function(x) 1:length(x) for empty inputs.","request_id":"review_001"}
```

Use a new ID per operation and the same ID and exact arguments on a retry.
Receipts are scoped to a stdio connection or authenticated HTTP principal.
The default cache holds up to 256 receipts for 600 seconds in memory.
Capacity exhaustion rejects new work until expiry. A restart or expiry
ends deduplication. Never depend on this cache for durable write protection.
Every authorized HTTP principal can reach all selected workers. Use distinct
servers for different permission sets. Anonymous HTTP calls are refused.

Check `isError`, `structuredContent$status` and `truncated` before consuming
text. `mcp_delegate_tool(client, "review", "Review one R function")` checks
the receipt and exposes only that worker's answer to a local manager.
Keep remote text untrusted. Input can be forwarded to the configured model
provider. Exclude secrets and do not enable unrelated local execution tools.

To grant a tool, set its `meta$delegatable = TRUE` and name it in
`allowed_tools = list(worker_id = "tool_name")`. Using the same mapping for
`direct_tools` requires one exact tool call and returns the tool's text
without asking the model to rewrite it. Only do this for trusted, bounded
output. R closures can access external state and are not an OS sandbox.

If you can verify a result independently, register a trusted function with
`checks = list(summary = verify_summary)`. It receives the original task and
the isolated result. Only a single logical TRUE releases the complete text.
A failed check, an exception or truncation withholds the answer. Set
`require_checked = TRUE` on the corresponding `mcp_delegate_tool()` to reject
unchecked receipts. Trust this flag only for a known server and a check whose
scope you understand. It describes the evidence when the receipt was first
issued. Give a revised task or dataset a new ID.

## Connect over HTTP

For Streamable HTTP, replace the last line of `server.R` with
`server$listen_http(port = 8000)` and start it with `Rscript --vanilla server.R`.
The listener needs Node.js 18 or newer on `PATH`. It uses only built-in Node
modules for HTTP framing. All MCP handlers run in R. Neither the HTTP client
nor stdio requires Node.js.

```r
client <- create_mcp_http_client("http://127.0.0.1:8000/mcp")
client$call_tool("add", list(x = 2, y = 3), timeout = 10)
client$close()
```

The listener binds to loopback by default. A non-loopback bind requires an
`authorize` callback. Use a TLS-terminating reverse proxy for remote access,
configure `origins` for allowed browser origins and validate bearer tokens
in `authorize`. Return a stable principal string for authorized users and
`FALSE` otherwise. `resource_metadata` supplies protected resource metadata
for a separate authorization server. Legacy sessions expire after 30 idle
minutes without an event stream. Each listener runs R handlers sequentially.

For a trusted OAuth-protected endpoint, pass `oauth = mcp_oauth()` to
`create_mcp_http_client()`. The interactive flow uses a browser, `httpuv`
and the loopback callback `http://127.0.0.1:1410/callback`. A custom
`authorize` function must obtain approval and return the full redirect URL.
Pre-registered clients require `client_id` and the exact `issuer`. The
client also supports a client metadata URL or dynamic registration,
PKCE S256, incremental scopes and in-memory refresh tokens. Reuse the
configuration only for the intended endpoint. Use HTTPS outside loopback.

### Service and enterprise credentials

Set `client_id` and pin `issuer` for noninteractive flows. Supply credentials
from your secret store. For workload identity and enterprise authorization
a zero-argument function can supply a fresh assertion on each exchange.

| `mcp_oauth(grant = ...)` | Additional arguments |
| --- | --- |
| `"client_credentials"` | `client_secret` or an openssl `private_key` for signed client authentication |
| `"jwt_bearer"` | `assertion` containing a workload JWT |
| `"enterprise"` | Client authentication, `assertion` containing an ID token and an `idp` configuration |

For enterprise authorization, `idp` contains `issuer`, `token_endpoint` on
that issuer's origin and the identity provider's `client_id`. The client
exchanges the ID token at that endpoint for an ID-JAG addressed to the
pinned authorization server, then redeems the ID-JAG for the MCP resource.

Install `jose` 3.0.0 or newer for signed client authentication, DPoP or the
authorization server. Set `dpop = TRUE` in `mcp_oauth()` to require a bound
token. The client signs a fresh ES256 proof per request and keeps separate
nonce state for each side of the exchange.

`mcp_authorization_server()` returns an httpuv application for a single
resource. Supply your own authenticated consent callback, trusted client
metadata lookup and P-256 signing key. Codes are single-use and expire in
60 seconds. Access tokens expire in five minutes. Configure `listen_http()`
with `authorize = mcp_access_token_validator(issuer, resource, public_key)`
and `dpop_url` equal to the public endpoint to enforce proof of possession.
Set `require_nonce = TRUE` to challenge proofs for a fresh nonce.
Authorization codes and replay protection live in one R process.
Distributed deployments need a shared store or a gateway that enforces
these checks.

## Background tasks

Before starting the listener, register a tool that returns an execution
plan. Pass serializable values to its worker and qualify package functions.
Workers run in separate R processes with the server's permissions.

```r
server$add_tool(function(n) {
  mcp_task(function(n) sum(seq_len(n)), args = list(n))
}, "total", parameters = list(type = "object",
     properties = list(n = list(type = "integer", minimum = 1, maximum = 1000000)),
     required = list("n")), task_support = "optional")
```

On modern connections, `call_tool()` automatically waits for the final
result. To keep the handle, use the following client code.

```r
job <- client$start_task("total", list(n = 100))
value <- if (identical(job$resultType, "task")) {
  client$wait_task(job$taskId, timeout = 30)
} else job
```

Use `get_task()`, `update_task()` and `cancel_task()` for manual control.
For an active task, subscribe to its ID and call `poll()` for updates.

```r
id <- client$subscribe(notifications = list(taskIds = list(job$taskId)))
client$poll(timeout = 2)
client$unsubscribe(id)
```

`wait_task()` services task input through the configured handlers. A timeout on an explicit wait
leaves the task available. `call_tool()` requests cancellation on timeout.

Optional tools run synchronously for clients without Tasks. Required tools
reject such calls before executing the handler. The server keeps up to 16
active tasks and 1,024 records in memory. Records expire after `ttl_ms`
from creation or when the listener stops. Use a stable authenticated
principal for owner isolation. On an anonymous server, keep task IDs private.

## Skills

Publish a named list of relative file paths and text or raw content.

```r
server$add_skill(list(
  "SKILL.md" = "---\nname: report\ndescription: Summarize a table\n---\nRead the guide.",
  "references/guide.md" = "Start with the row count."
))
```

`list_skills()` and `get_skill(uri)` retrieve manifests without fetching
files. After approval, `client$read_skill(entry)` checks the size, SHA-256
digest and YAML frontmatter of `SKILL.md`. Pass a listed file URI as the
second argument to read one supporting file. `read_directory()` lists
children without changing the approved manifest. Dynamic manifests require
explicit `allow_dynamic = TRUE` and provide no digest protection. Treat
content as untrusted data and keep the server identity with each manifest.
The package never executes a skill or grants it permissions.

## Data and callbacks

- `add_tool()` accepts an aisdk tool or an R function. For untyped arguments,
  supply `parameters` as an aisdk schema or an object JSON Schema. Use a list
  for JSON arrays, including one-element arrays such as `required = list("x")`.
  Input validation precedes execution. Both sides check declared output
  schemas when the definition is known. Local schema references are supported.
  External references are never fetched.
- Scalars normally yield text. A named list produces `structuredContent`
  and a text fallback. A data frame produces a `rows` array. Use `mcp_media()`
  for raw image or audio bytes and `mcp_plot()` for a plotting function or
  ggplot. Returning a ggplot also renders a PNG automatically.
- `call_tool()` raises `mcp_tool_error` with the original `result` on tool
  failure. Use `error_on_failure = FALSE` to inspect raw `isError` results.
  `call_tool_data()` extracts structured output or parses a JSON text result.
  `as_sdk_tools()` simplifies text-only replies and preserves rich replies.
  JSON-RPC failures raise `mcp_rpc_error` with `code` and optional `data`.
- List methods follow opaque cursors automatically. Use `list_resources()`,
  `list_resource_templates()`, `list_prompts()` and `complete()` for discovery.
  `add_resource_template()` accepts simple path variables such as
  `data://tables/{id}`. Validate decoded variables before accessing files.
- Supply `on_progress` or `on_notification` for events. A handler may call
  `client$cancel()`. Long-running R tools should call `server$checkpoint()`
  or `server$progress()` regularly. Cancellation is cooperative. Request
  timeouts raise `mcp_timeout`. The client runs one active RPC at a time.
- `client$subscribe(uri)` and `client$poll(timeout = 2)` deliver updates from
  `server$resource_updated(uri)`. Use `unsubscribe()` with the subscription
  ID on modern servers or the resource URI on legacy servers.
- Sampling, elicitation and roots require explicit handlers. Use
  `mcp_sampling_handler(model)` for text generation on a trusted server.
  Elicitation callbacks should obtain user approval before returning
  `action = "accept"`. Roots callbacks should expose only approved paths.
  `server$request_input()` accepts named requests for these three operations.
  Modern handlers run again on each input round. Collect inputs before
  performing side effects. Continuations expire after ten minutes and are
  bound to the operation and principal. Use idempotent writes if a caller
  might retry.

## Named endpoints and workflows

Use `list_mcp_http_servers()` to see the built-in registry. When you connect
by name, the client checks that the server still advertises the expected
tools. For offline use, pass a function that takes one JSON-RPC message
as `transport`.

```r
gps <- create_mcp_http_client_for("gpsadb")
info <- gps$call_tool_data("get_database_info")
gps$close()
```

Use `combine_mcp_tools(gpsadb = client_a, uniprot = client_b)` to prefix
tool names when several clients share a model. `mcp_action()` binds a tool
to a data-first function. `mcp_intent()` proposes workflow code and
`mcp_check()` checks calls against tool schemas. Review generated code
before running it with `mcp_run()`. `mcp_explain()` interprets the results.

## Discovery and routing

`mcp_discover()$search_registry("filesystem")` queries the
[MCP Registry](https://registry.modelcontextprotocol.io/) and returns one
page. Pass its cursor to continue. `scan_network()` resolves advertised
services through `dns-sd` or `avahi-browse` when available. Review discovered
endpoints before connecting. No discovered command runs automatically.

Use `router <- mcp_router()` and `router$add_client("local", client)` to
aggregate live clients. The first tool keeps its name. Later collisions use
a client prefix, with a numeric suffix when necessary. `router$refresh()`
rebuilds aliases after a list change. `router$close()` closes all clients.

## Protocol support and verification

The default `protocol_version = "auto"` probes `server/discover` and falls
back to the initialize handshake for older peers. Pin a dated revision for
servers that require their first message to be `initialize`. When pinning
`"2026-07-28"`, call `client$discover()` explicitly if metadata is needed.
Use `create_mcp_sse_client()` only for legacy two-endpoint HTTP + SSE servers.

| Revision | Lifecycle | Client scenarios | Server scenarios |
| --- | --- | ---: | ---: |
| 2026-07-28 | Per-request metadata and multi-round input | 32/32 | 37/37 |
| 2025-11-25 | Initialize and session | 18/18 | 30/30 |
| 2025-06-18, 2025-03-26, 2024-11-05 | Legacy handshake | R stdio | R stdio |

The table counts the required scenarios in the frozen manifests of
[official conformance 0.2.0](https://github.com/modelcontextprotocol/conformance/releases/tag/v0.2.0).
The verification script also runs the full suites for each dated revision
from March 2025, the draft, the extension suite and the authorization server.
It checks all 116 distinct inventory entries. The runner exercises 115
scenarios with assertions. Its
[task notification scenario](https://github.com/modelcontextprotocol/conformance/blob/v0.2.0/src/scenarios/server/tasks/notifications.ts)
always reports a skip. An independent integration test checks task updates
on a real `subscriptions/listen` stream. The script also exercises Python
and TypeScript SDKs in both directions.

From a checkout, run the R tests with `devtools::test()`. To repeat the
integration checks, use a disposable Python environment with Python 3.12,
Node.js 22 and the R package's suggested dependencies.

```sh
R CMD INSTALL .
python3 -m pip install -r tools/conformance/requirements.txt
npm ci --ignore-scripts --prefix tools/conformance
bash tools/conformance/run.sh
```

Set `MCP_CONFORMANCE_REPORT` to a writable file path to save the scenario
inventory and assertion counts without credential-bearing HTTP logs.
