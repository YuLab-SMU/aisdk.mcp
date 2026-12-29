# Ephemeral, single-user, loopback-only authorization provider. The package
# implements the protocol. This fixture supplies a pinned client metadata
# document and consent for the synthetic user only.
library(aisdk.mcp)
args <- commandArgs(TRUE)
port <- as.integer(args[1L])
issuer <- paste0("http://127.0.0.1:", port)
callback <- paste0("http://127.0.0.1:", as.integer(args[2L]), "/callback")
resource <- paste0("http://127.0.0.1:", as.integer(args[3L]), "/mcp")
metadata <- list(client_id = "https://conformance.example.invalid/client.json",
                 client_name = "Loopback conformance client", redirect_uris = list(callback),
                 token_endpoint_auth_method = "none")
key <- openssl::ec_keygen("P-256")
app <- mcp_authorization_server(issuer, resource,
  client_lookup = function(id) if (identical(id, metadata$client_id)) metadata,
  consent = function(req, client, params) {
    if (req$REMOTE_ADDR == "127.0.0.1" && identical(req$HTTP_HOST, paste0("127.0.0.1:", port)) &&
        identical(params$resource, resource)) "synthetic-user"
  }, signing_key = key, require_nonce = TRUE)
writeLines(as.character(jose::write_jwk(as.list(key)$pubkey)), args[4L])
httpuv::runServer("127.0.0.1", port, app)
