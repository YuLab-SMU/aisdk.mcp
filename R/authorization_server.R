mcp_as_reply <- function(status, value, headers = list()) {
  list(status = as.integer(status), headers = c(headers, list(
    "Content-Type" = "application/json", "Cache-Control" = "no-store", Pragma = "no-cache")),
    body = as.character(mcp_serialize(value)))
}

mcp_as_params <- function(text) {
  if (!mcp_nonempty(text) || nchar(text, type = "bytes") > 16384L || grepl("#", text)) {
    stop("Invalid OAuth parameters")
  }
  mcp_object(httr2::url_parse(paste0("https://localhost/?", text))$query)
}

#' OAuth authorization code endpoints for a single MCP resource
#'
#' A minimal httpuv application supporting public clients, client metadata
#' documents, S256 PKCE, one-use authorization codes and ES256 DPoP.
#' The host supplies authenticated consent and trusted client metadata.
#' Serve behind a trusted TLS terminator outside loopback. Use a single
#' process for the in-memory codes and proof replay cache. Access tokens
#' last five minutes. Refresh tokens and user authentication are out of scope.
#'
#' @param issuer Public origin of this authorization server, without trailing slash.
#' @param resource Canonical protected resource URI.
#' @param client_lookup Function of client ID returning trusted metadata with
#'   `client_id`, `redirect_uris` and `token_endpoint_auth_method = "none"`,
#'   or NULL to reject. Resolve HTTPS metadata URLs from an approved registry
#'   or cache. Never fetch arbitrary client-supplied URLs.
#' @param consent Function of the httpuv request, client metadata and authorization
#'   parameters. It must authenticate the user and check consent for the client,
#'   resource and requested scopes. Return an authorized subject string or NULL
#'   to deny. Do not derive the subject from untrusted query parameters.
#' @param signing_key Private P-256 key from openssl. Use a dedicated key.
#' @param require_dpop Require proof of possession for all token exchanges.
#' @param require_nonce Require a nonce challenge when using DPoP.
#' @return An app for `httpuv::runServer()`. Install jose 3.0.0 or newer.
#' @seealso [mcp_access_token_validator()], [mcp_oauth()]
#' @export
mcp_authorization_server <- function(issuer, resource, client_lookup, consent, signing_key,
                                     require_dpop = FALSE, require_nonce = FALSE) {
  mcp_jose()
  u <- mcp_http_url(issuer, secure = TRUE)
  mcp_http_url(resource, secure = TRUE)
  stopifnot(!length(u$query), u$path %in% c("", "/"), !endsWith(issuer, "/"),
            is.function(client_lookup), is.function(consent), inherits(signing_key, "key"),
            identical(as.list(signing_key)$data$curve, "P-256"),
            is.logical(require_dpop), length(require_dpop) == 1L, !is.na(require_dpop),
            is.logical(require_nonce), length(require_nonce) == 1L, !is.na(require_nonce))
  verify <- mcp_dpop_verifier()
  codes <- new.env(parent = emptyenv())
  meta <- list(issuer = issuer, authorization_endpoint = paste0(issuer, "/authorize"),
               token_endpoint = paste0(issuer, "/token"), response_types_supported = list("code"),
               grant_types_supported = list("authorization_code"), code_challenge_methods_supported = list("S256"),
               token_endpoint_auth_methods_supported = list("none"),
               client_id_metadata_document_supported = TRUE,
               authorization_response_iss_parameter_supported = TRUE,
               dpop_signing_alg_values_supported = list("ES256"))
  error <- function(reason = "invalid_request") mcp_as_reply(400L, list(error = reason))
  authorize <- function(req) {
    p <- mcp_as_params(sub("^[?]", "", req$QUERY_STRING))
    if (!mcp_nonempty(p$client_id) || !mcp_nonempty(p$state) ||
        !identical(p$response_type, "code") || !identical(p$resource, resource) ||
        !identical(p$code_challenge_method, "S256") || !mcp_nonempty(p$code_challenge) ||
        !grepl("^[A-Za-z0-9_-]{43}$", p$code_challenge)) return(error())
    client <- client_lookup(p$client_id)
    if (!identical(client$client_id, p$client_id) ||
        !identical(client$token_endpoint_auth_method, "none") ||
        !mcp_nonempty(p$redirect_uri) || !p$redirect_uri %in% client$redirect_uris) return(error())
    target <- mcp_http_url(p$redirect_uri, secure = TRUE)
    if (any(names(target$query) %in% c("iss", "code", "state", "error"))) return(error())
    subject <- consent(req, client, p)
    if (!mcp_nonempty(subject)) return(mcp_as_reply(403L, list(error = "access_denied")))
    now <- mcp_now()
    for (id in ls(codes, all.names = TRUE)) {
      if (codes[[id]]$expires <= now) rm(list = id, envir = codes)
    }
    if (length(codes) >= 1024L) return(mcp_as_reply(503L, list(error = "temporarily_unavailable")))
    code <- mcp_random_id()
    codes[[code]] <- list(client_id = p$client_id, redirect_uri = p$redirect_uri,
      challenge = p$code_challenge, expires = now + 60, subject = subject, scope = p$scope,
      jkt = p$dpop_jkt, nonce = if (require_nonce) mcp_random_id())
    query <- c(target$query, list(code = code, state = p$state, iss = issuer))
    mcp_as_reply(302L, mcp_object(), list(Location = httr2::url_modify(p$redirect_uri, query = query)))
  }

  token <- function(req) {
    if (!startsWith(tolower(req$CONTENT_TYPE %||% ""), "application/x-www-form-urlencoded") ||
        !is.null(req$HTTP_AUTHORIZATION)) return(error())
    p <- mcp_as_params(rawToChar(req$rook.input$read(16385L)))
    if (!identical(p$grant_type, "authorization_code") || !mcp_nonempty(p$code) ||
        !mcp_nonempty(p$code_verifier) || !grepl("^[a-zA-Z0-9._~-]{43,128}$", p$code_verifier)) {
      return(error())
    }
    record <- codes[[p$code]]
    if (is.null(record) || record$expires <= mcp_now() || !identical(p$resource, resource) ||
        !identical(record$client_id, p$client_id) || !identical(record$redirect_uri, p$redirect_uri) ||
        !identical(record$challenge, mcp_s256(p$code_verifier))) return(error("invalid_grant"))
    proof <- req$HTTP_DPOP
    jkt <- NULL
    if (require_dpop || !is.null(proof) || !is.null(record$jkt)) {
      if (!mcp_nonempty(proof)) return(error("invalid_dpop_proof"))
      if (require_nonce && !isTRUE(record$challenged)) {
        codes[[p$code]]$challenged <- TRUE
        return(mcp_as_reply(400L, list(error = "use_dpop_nonce"), list("DPoP-Nonce" = record$nonce)))
      }
      jkt <- tryCatch(verify(proof, meta$token_endpoint, "POST", jkt = record$jkt,
                             nonce = record$nonce), error = function(e) NULL)
      if (is.null(jkt)) return(error("invalid_dpop_proof"))
    }
    rm(list = p$code, envir = codes)
    now <- floor(as.numeric(Sys.time()))
    claim <- jose::jwt_claim(iss = issuer, sub = record$subject, aud = resource,
      jti = mcp_random_id(), iat = now, exp = now + 300, client_id = p$client_id,
      token_use = "access", scope = record$scope, cnf = if (!is.null(jkt)) list(jkt = jkt))
    result <- list(access_token = jose::jwt_encode_sig(claim, signing_key),
                   token_type = if (is.null(jkt)) "Bearer" else "DPoP", expires_in = 300L)
    result$scope <- record$scope
    mcp_as_reply(200L, result)
  }

  list(call = function(req) {
    tryCatch({
      path <- req$PATH_INFO
      if (req$REQUEST_METHOD == "GET" && path == "/.well-known/oauth-authorization-server") {
        return(mcp_as_reply(200L, meta))
      }
      if (req$REQUEST_METHOD == "GET" && path == "/authorize") return(authorize(req))
      if (req$REQUEST_METHOD == "POST" && path == "/token") return(token(req))
      mcp_as_reply(404L, list(error = "not_found"))
    }, error = function(e) error())
  })
}

#' Validate access tokens issued by an MCP authorization server
#'
#' @usage
#' mcp_access_token_validator(issuer, resource, public_key,
#'                            scopes = character())
#' @param issuer Exact issuer URI.
#' @param resource Expected audience.
#' @param public_key The issuer's trusted openssl P-256 public key.
#' @param scopes Character vector of required scopes.
#' @return A token validator for `McpServer$listen_http(authorize = ...)`.
#'   For DPoP tokens also configure `dpop_url` on the listener.
#' @seealso [mcp_authorization_server()]
#' @export
mcp_access_token_validator <- function(issuer, resource, public_key, scopes = character()) {
  mcp_jose()
  stopifnot(mcp_nonempty(issuer), mcp_nonempty(resource), inherits(public_key, "pubkey"),
            inherits(public_key, "ecdsa"), identical(as.list(public_key)$data$curve, "P-256"),
            is.character(scopes))
  function(token) {
    tryCatch({
      if (!mcp_nonempty(token) || nchar(token) > 16384L ||
          !grepl("^[A-Za-z0-9_-]+[.][A-Za-z0-9_-]+[.][A-Za-z0-9_-]{86}$", token)) return(FALSE)
      # jose also accepts file inputs. Require literal JSON objects before
      # decoding either part of an untrusted token.
      parts <- strsplit(token, ".", fixed = TRUE)[[1L]]
      objects <- lapply(parts[1:2], function(part) {
        jsonlite::parse_json(rawToChar(jose::base64url_decode(part)), simplifyVector = FALSE)
      })
      if (!all(vapply(objects, mcp_is_object, logical(1))) ||
          !identical(objects[[1L]][["alg"]], "ES256") ||
          !identical(objects[[1L]][["typ"]], "JWT") || !is.null(objects[[1L]]$crit)) return(FALSE)
      claim <- jose::jwt_decode_sig(token, public_key)
      if (!identical(claim$iss, issuer) || !identical(claim$aud, resource) ||
          !identical(claim$token_use, "access") || !mcp_nonempty(claim$sub) ||
          !is.numeric(claim$exp) || !isTRUE(claim$exp > as.numeric(Sys.time())) ||
          !all(scopes %in% strsplit(claim$scope %||% "", " +")[[1L]])) return(FALSE)
      if (is.null(claim$cnf)) return(claim$sub)
      if (!mcp_nonempty(claim$cnf$jkt)) return(FALSE)
      list(principal = claim$sub, jkt = claim$cnf$jkt)
    }, error = function(e) FALSE)
  }
}
