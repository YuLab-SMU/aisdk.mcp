library(aisdk.mcp)
args <- commandArgs(TRUE)
port <- as.integer(args[1L])
url <- paste0("http://127.0.0.1:", port, "/mcp")
issuer <- paste0("http://127.0.0.1:", as.integer(args[2L]))
key <- jose::read_jwk(readLines(args[3L])[1L])
validate <- mcp_access_token_validator(issuer, url, key, scopes = "read")
server <- create_mcp_server("proof-bound-resource")
server$add_tool(function() "authenticated", "identity")
server$listen_http(port, authorize = validate, dpop_url = url, require_nonce = TRUE,
  resource_metadata = list(resource = url, authorization_servers = list(issuer),
                           scopes_supported = list("read")))
