library(aisdk.mcp)
url <- commandArgs(TRUE)[1L]
stopifnot(httr2::url_parse(url)$hostname == "127.0.0.1")
request <- function(target, verb = "GET", headers = list()) {
  httr2::request(target) |>
    httr2::req_method(verb) |>
    httr2::req_headers(!!!headers) |>
    httr2::req_error(is_error = function(resp) FALSE) |>
    httr2::req_timeout(5) |>
    httr2::req_perform()
}
challenge <- request(url)
stopifnot(httr2::resp_status(challenge) == 401L,
          grepl("resource_metadata=", httr2::resp_header(challenge, "www-authenticate")))
metadata <- request(sub("/mcp$", "/.well-known/oauth-protected-resource/mcp", url))
stopifnot(identical(httr2::resp_body_json(metadata)$resource, url))
a <- list(Authorization = "Bearer test-user-a")
foreign <- request(url, headers = c(a, list(Origin = "https://example.org")))
stopifnot(httr2::resp_status(foreign) == 403L)
cl <- create_mcp_http_client(url, headers = a)
stopifnot(length(cl$list_tools()) == 4L)
cl$close()
init <- httr2::request(url) |>
  httr2::req_headers(!!!a, Accept = "application/json, text/event-stream") |>
  httr2::req_body_json(list(jsonrpc = "2.0", id = 1, method = "initialize",
    params = list(protocolVersion = "2025-11-25", capabilities = structure(list(), names = character()),
                  clientInfo = list(name = "test", version = "1")))) |>
  httr2::req_timeout(5) |>
  httr2::req_perform()
id <- httr2::resp_header(init, "mcp-session-id")
b <- list(Authorization = "Bearer test-user-b", "Mcp-Session-Id" = id)
a[["Mcp-Session-Id"]] <- id
stopifnot(!is.null(id),
          httr2::resp_status(request(url, "DELETE", b)) == 404L,
          httr2::resp_status(request(url, "DELETE", a)) == 204L,
          httr2::resp_status(request(url, "DELETE", a)) == 404L)
cat("PASS HTTP bearer access, origin validation, resource metadata and session isolation\n")
