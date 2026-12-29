# Loopback-only driver for the official MCP conformance suite.
library(aisdk.mcp)

exercise_client <- function(url, scenario, version) {
  local_url <- function(x) httr2::url_parse(x)$hostname %in% c("localhost", "127.0.0.1")
  stopifnot(local_url(url))
  args <- list(url = url, protocol_version = version, timeout = 30)
  if (startsWith(scenario, "auth/")) {
    context <- jsonlite::fromJSON(Sys.getenv("MCP_CONFORMANCE_CONTEXT", "{}"))
    authorize <- function(url) {
      stopifnot(local_url(url))
      resp <- httr2::request(url) |>
        httr2::req_options(followlocation = FALSE) |>
        httr2::req_perform()
      httr2::resp_header(resp, "location")
    }
    grant <- switch(scenario,
      "auth/client-credentials-jwt" =, "auth/client-credentials-basic" = "client_credentials",
      "auth/wif-jwt-bearer" = "jwt_bearer",
      "auth/enterprise-managed-authorization" = "enterprise", "authorization_code")
    if (grant != "authorization_code") {
      # The runner provisions ephemeral loopback issuers for these credentials.
      metadata <- httr2::url_modify(url, path = "/.well-known/oauth-protected-resource/mcp")
      context$issuer <- httr2::request(metadata) |>
        httr2::req_options(followlocation = FALSE) |>
        httr2::req_perform() |> httr2::resp_body_json()
      context$issuer <- context$issuer$authorization_servers[[1L]]
      stopifnot(local_url(context$issuer))
    }
    if (grant == "enterprise") stopifnot(local_url(context$idp_token_endpoint))
    args$oauth <- mcp_oauth(
      grant = grant, assertion = if (grant == "enterprise") context$idp_id_token else context$valid_jwt,
      idp = list(issuer = context$idp_issuer, token_endpoint = context$idp_token_endpoint,
                 client_id = context$idp_client_id),
      dpop = startsWith(scenario, "auth/dpop"),
      private_key = if (!is.null(context$private_key_pem)) openssl::read_key(context$private_key_pem),
      client_id = context$client_id, client_secret = context$client_secret,
      issuer = context$issuer, authorize = authorize,
      redirect_uri = "http://localhost:3000/callback",
      metadata_url = "https://conformance-test.local/client-metadata.json"
    )
  }
  if (scenario == "request-metadata") {
    args$protocol_version <- "auto"
    args$roots_handler <- function(p) list(roots = list())
    args$sampling_handler <- function(p) stop("No model connected")
    args$elicitation_handler <- function(p) list(action = "decline")
  }
  if (scenario == "elicitation-sep1034-client-defaults") {
    args$elicitation_handler <- function(p) {
      list(action = "accept", content = lapply(p$requestedSchema$properties, `[[`, "default"))
    }
  }
  if (scenario == "sep-2322-client-request-state") {
    first <- TRUE
    args$elicitation_handler <- function(p) {
      if (first) {
        first <<- FALSE
        client$call_tool("test_mrtr_unrelated")
      }
      list(action = "accept", content = list(confirmed = TRUE))
    }
  }
  client <- do.call(create_mcp_http_client, args)
  on.exit(client$close())
  if (scenario == "initialize") return()
  if (startsWith(scenario, "sep-2640-client-")) {
    entry <- client$list_skills()[[1L]]
    if (scenario == "sep-2640-client-no-prefetch") return()
    client$read_skill(entry)
    client$read_skill(entry, entry$resources[[2L]]$uri)
    return()
  }
  tools <- client$list_tools()
  if (startsWith(scenario, "auth/")) {
    client$call_tool("test-tool")
  } else if (scenario == "tools_call") {
    client$call_tool("add_numbers", list(a = 2, b = 3))
  } else if (scenario == "sse-retry") {
    client$call_tool("test_reconnection")
  } else if (scenario == "elicitation-sep1034-client-defaults") {
    client$call_tool("test_client_elicitation_defaults")
  } else if (scenario == "sep-2322-client-request-state") {
    client$call_tool("test_mrtr_echo_state")
    client$call_tool("test_mrtr_no_state")
    client$call_tool("test_mrtr_no_result_type")
  } else if (scenario == "http-standard-headers") {
    # This mock also grades both handshake headers. Exercise them on a
    # separate stateful connection, then use the requested modern lifecycle.
    stateful <- create_mcp_http_client(url, protocol_version = "2025-11-25", timeout = 10)
    stateful$close()
    for (tool in tools) client$call_tool(tool$name)
    for (res in client$list_resources()) client$read_resource(res$uri)
    for (prompt in client$list_prompts()) client$get_prompt(prompt$name)
  } else if (scenario == "http-invalid-tool-headers") {
    for (tool in tools) client$call_tool(tool$name, list(region = "us-east-1"))
  } else if (scenario == "http-custom-headers") {
    client$call_tool("test_custom_headers", list(
      region = "us-east-1", priority = 42L, verbose = FALSE, debug = TRUE,
      empty_val = "", method_val = "example", float_val = 1.5,
      non_ascii_val = "\u4e2d\u6587", whitespace_val = " padded ",
      leading_space_val = " space", trailing_space_val = "space ",
      internal_space_val = "a b", control_char_val = "a\u0001b",
      crlf_val = "a\r\nb", tab_val = "\ta", query = "example"
    ))
    client$call_tool("test_custom_headers_null", list(region = "us-east-1",
      priority = 1L, verbose = NULL, query = "example"))
  } else if (scenario == "json-schema-2020-12-preservation") {
    for (tool in tools) if (tool$name == "json_schema_2020_12_tool") {
      client$call_tool("json_schema_echo", list(schema = tool$inputSchema))
    }
  }
  invisible(NULL)
}
exercise_client(commandArgs(TRUE)[1L], Sys.getenv("MCP_CONFORMANCE_SCENARIO"),
                Sys.getenv("MCP_CONFORMANCE_PROTOCOL_VERSION", "auto"))
