library(aisdk.mcp)
args <- commandArgs(TRUE)
resource <- args[1L]
issuer <- paste0("http://127.0.0.1:", as.integer(args[2L]))
redirect <- paste0("http://127.0.0.1:", as.integer(args[3L]), "/callback")
stopifnot(httr2::url_parse(resource)$hostname == "127.0.0.1")
auth <- mcp_oauth(metadata_url = "https://conformance.example.invalid/client.json",
  issuer = issuer, redirect_uri = redirect, dpop = TRUE, authorize = function(url) {
    stopifnot(startsWith(url, paste0(issuer, "/authorize?")))
    response <- httr2::request(url) |> httr2::req_options(followlocation = FALSE) |>
      httr2::req_timeout(5) |> httr2::req_perform()
    httr2::resp_header(response, "Location")
  })
cl <- create_mcp_http_client(resource, oauth = auth, timeout = 10)
stopifnot(cl$call_tool("identity")$content[[1L]]$text == "authenticated")
cl$close()
headers <- auth$authorization(resource, "GET", resource)
get_status <- function(h) {
  resp <- httr2::request(resource) |> httr2::req_headers(!!!h) |>
    httr2::req_error(is_error = function(resp) FALSE) |> httr2::req_timeout(5) |> httr2::req_perform()
  httr2::resp_status(resp)
}
# Modern GET without a session is unsupported after successful authorization.
stopifnot(get_status(headers) == 405L, get_status(headers) == 401L,
          get_status(list(Authorization = sub("^DPoP ", "Bearer ", headers$Authorization))) == 401L)
cat("PASS CIMD, PKCE, AS and resource nonces, DPoP access, replay and downgrade rejection\n")
