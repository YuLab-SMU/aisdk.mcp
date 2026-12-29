# OAuth for Streamable HTTP. All grants are bound to the requested resource
# and exact issuer. Credentials live only in the configuration's closure.
mcp_challenge_param <- function(header, name) {
  if (!mcp_string(header)) return(NULL)
  hit <- regmatches(header, regexec(paste0('(?:^|[ ,])', name,
    '\\s*=\\s*(?:"([^"]*)"|([^ ,]+))'), header, perl = TRUE, ignore.case = TRUE))[[1L]]
  if (length(hit)) paste0(hit[2L], hit[3L]) else NULL
}

mcp_oauth_url <- function(url, base) {
  target <- mcp_http_url(url, secure = TRUE)
  source <- mcp_http_url(base, secure = TRUE)
  local <- c("localhost", "127.0.0.1", "::1", "[::1]")
  if (!tolower(source$hostname) %in% local &&
      (target$scheme != "https" || tolower(target$hostname) %in% local)) {
    stop("Rejected OAuth metadata endpoint")
  }
  invisible(url)
}

mcp_metadata <- function(urls, base, fallback = NULL) {
  for (url in unique(urls)) {
    mcp_oauth_url(url, base)
    resp <- mcp_http_request(url) |> httr2::req_timeout(10) |> httr2::req_perform()
    if (httr2::resp_status(resp) == 200L) {
      return(httr2::resp_body_json(resp, simplifyVector = FALSE))
    }
    if (!httr2::resp_status(resp) %in% c(404L, 405L)) stop("OAuth metadata request failed")
  }
  if (!is.null(fallback)) return(fallback)
  stop("No OAuth metadata found")
}

mcp_discover_oauth <- function(url, challenge, issuer, code = TRUE, legacy = FALSE) {
  if (legacy) {
    # Only a client explicitly using March 2025 may assume root endpoints.
    origin <- sub("/+$", "", httr2::url_modify(url, path = "/", query = list()))
    if (!is.null(issuer) && !identical(issuer, origin)) stop("OAuth issuer mismatch")
    meta <- mcp_metadata(paste0(origin, "/.well-known/oauth-authorization-server"), url,
      list(issuer = origin, authorization_endpoint = paste0(origin, "/authorize"),
           registration_endpoint = paste0(origin, "/register"), token_endpoint = paste0(origin, "/token")))
    if (!identical(meta$issuer, origin)) stop("Authorization metadata issuer mismatch")
    mcp_oauth_url(meta$authorization_endpoint, url)
    mcp_oauth_url(meta$token_endpoint, url)
    return(list(resource = list(resource = url), as = meta))
  }
  path <- sub("/$", "", mcp_http_url(url, secure = TRUE)$path)
  prm <- mcp_challenge_param(challenge, "resource_metadata")
  candidates <- prm %||% vapply(c(path, ""), function(p) {
    httr2::url_modify(url, path = paste0("/.well-known/oauth-protected-resource", p), query = list())
  }, character(1), USE.NAMES = FALSE)
  resource <- mcp_metadata(candidates, url)
  target <- resource$resource
  if (!identical(mcp_origin(url), mcp_origin(target)) ||
      !startsWith(paste0(path, "/"), paste0(sub("/$", "", mcp_http_url(target)$path), "/"))) {
    stop("Protected resource does not match the MCP endpoint")
  }
  issuers <- unlist(resource$authorization_servers, use.names = FALSE)
  if (!length(issuers)) stop("No authorization server advertised")
  if (is.null(issuer)) issuer <- issuers[[1L]]
  if (!issuer %in% issuers) stop("Authorization server does not match configured issuer")
  mcp_oauth_url(issuer, url)
  prefix <- sub("/$", "", mcp_http_url(issuer)$path)
  well_known <- c(paste0("/.well-known/oauth-authorization-server", prefix),
                  paste0("/.well-known/openid-configuration", prefix),
                  paste0(prefix, "/.well-known/openid-configuration"))
  metadata <- mcp_metadata(vapply(well_known, function(p) {
    httr2::url_modify(issuer, path = p, query = list())
  }, character(1)), url)
  if (!identical(metadata$issuer, issuer)) stop("Authorization metadata issuer mismatch")
  for (endpoint in c(if (code) "authorization_endpoint", "token_endpoint")) {
    mcp_oauth_url(metadata[[endpoint]], url)
  }
  methods <- metadata$code_challenge_methods_supported
  if (code && !is.null(methods) && !"S256" %in% methods) stop("Authorization server lacks PKCE S256")
  list(resource = resource, as = metadata)
}

mcp_register <- function(meta, redirect, metadata_url) {
  if (isTRUE(meta$client_id_metadata_document_supported) && !is.null(metadata_url)) {
    if (!identical(mcp_http_url(metadata_url)$scheme, "https")) stop("CIMD URL must use HTTPS")
    return(list(client_id = metadata_url, token_endpoint_auth_method = "none"))
  }
  if (is.null(meta$registration_endpoint)) stop("Pre-registered client credentials are required")
  mcp_oauth_url(meta$registration_endpoint, meta$issuer)
  registration <- list(client_name = "aisdk.mcp", application_type = "native",
                       redirect_uris = list(redirect), response_types = list("code"),
                       grant_types = list("authorization_code", "refresh_token"),
                       token_endpoint_auth_method = "none")
  resp <- mcp_http_request(meta$registration_endpoint) |>
    httr2::req_body_raw(charToRaw(mcp_serialize(registration)), type = "application/json") |>
    httr2::req_timeout(15) |> httr2::req_perform()
  if (!httr2::resp_status(resp) %in% c(200L, 201L)) stop("OAuth client registration failed")
  httr2::resp_body_json(resp, simplifyVector = FALSE)
}

mcp_token <- function(as_meta, client, params, dpop = NULL) {
  if (!mcp_nonempty(client$client_id)) stop("Missing OAuth client id")
  method <- client$token_endpoint_auth_method
  if (is.null(method)) {
    supported <- as_meta$token_endpoint_auth_methods_supported %||% list("client_secret_basic")
    method <- if (!is.null(client$private_key)) "private_key_jwt" else
      if (is.null(client$client_secret)) "none" else
        intersect(c("client_secret_basic", "client_secret_post", "none"), unlist(supported))[1L]
  }
  if (isTRUE(method %in% c("client_secret_basic", "client_secret_post")) &&
      !mcp_nonempty(client$client_secret)) stop("Missing OAuth client secret")
  req <- mcp_http_request(as_meta$token_endpoint)
  if (identical(method, "client_secret_basic")) {
    req <- httr2::req_auth_basic(req, utils::URLencode(client$client_id, reserved = TRUE),
                                 utils::URLencode(client$client_secret, reserved = TRUE))
  } else if (identical(method, "client_secret_post") || identical(method, "none")) {
    params$client_id <- client$client_id
    if (method == "client_secret_post") params$client_secret <- client$client_secret
  } else if (identical(method, "private_key_jwt")) {
    params$client_id <- client$client_id
    params$client_assertion_type <- "urn:ietf:params:oauth:client-assertion-type:jwt-bearer"
  } else stop("Unsupported OAuth token endpoint authentication")
  for (attempt in 1:2) {
    request <- req
    if (identical(method, "private_key_jwt")) {
      now <- floor(as.numeric(Sys.time()))
      claim <- jose::jwt_claim(iss = client$client_id, sub = client$client_id,
        aud = as_meta$issuer, iat = now, exp = now + 60, jti = mcp_random_id())
      params$client_assertion <- jose::jwt_encode_sig(claim, client$private_key)
    }
    if (!is.null(dpop)) {
      proof <- mcp_dpop_proof(dpop, as_meta$token_endpoint, "POST")
      request <- httr2::req_headers(request, DPoP = proof)
    }
    resp <- httr2::req_body_form(request, !!!params) |>
      httr2::req_timeout(15) |> httr2::req_perform()
    status <- httr2::resp_status(resp)
    nonce <- httr2::resp_header(resp, "DPoP-Nonce")
    if (!is.null(dpop) && mcp_nonempty(nonce)) dpop$as_nonce <- nonce
    if (status == 200L) break
    error <- tryCatch(httr2::resp_body_json(resp)$error, error = function(e) NULL)
    if (attempt == 2L || status != 400L || is.null(dpop) || !mcp_nonempty(nonce) ||
        !identical(error, "use_dpop_nonce")) {
      stop("OAuth token exchange failed", if (isTRUE(error %in% c("invalid_grant",
        "invalid_scope", "unauthorized_client", "invalid_client"))) paste0(" (", error, ")"))
    }
  }
  grant <- httr2::resp_body_json(resp, simplifyVector = FALSE)
  expected <- if (is.null(dpop)) "bearer" else "dpop"
  if (!mcp_nonempty(grant$access_token) || grepl("[[:space:][:cntrl:]]", grant$access_token) ||
      !identical(tolower(grant$token_type %||% "bearer"), expected)) {
    stop("Invalid OAuth token or unexpected token type")
  }
  if (!is.null(grant$expires_in) &&
      (!is.numeric(grant$expires_in) || length(grant$expires_in) != 1L ||
       !is.finite(grant$expires_in) || grant$expires_in < 0)) stop("Invalid OAuth token lifetime")
  grant$expires <- as.numeric(Sys.time()) + (grant$expires_in %||% Inf)
  grant
}

mcp_authorization_code <- function(discovery, credentials, redirect, scope, authorize, dpop) {
  meta <- discovery$as
  pkce <- httr2::oauth_flow_auth_code_pkce()
  state <- mcp_random_id()
  client <- httr2::oauth_client(credentials$client_id, meta$token_endpoint)
  params <- list(code_challenge = pkce$challenge, code_challenge_method = pkce$method,
                 resource = discovery$resource$resource)
  if (!is.null(dpop)) params$dpop_jkt <- dpop$jkt
  auth_url <- httr2::oauth_flow_auth_code_url(client, meta$authorization_endpoint,
    redirect_uri = redirect, scope = scope, state = state,
    auth_params = params)
  if (is.null(authorize)) {
    if (!interactive() || !requireNamespace("httpuv", quietly = TRUE)) {
      stop("Interactive OAuth requires httpuv or an explicit authorize callback")
    }
    if (!mcp_http_url(redirect)$hostname %in% c("127.0.0.1", "localhost")) {
      stop("The built-in callback listener requires a loopback address")
    }
    utils::browseURL(auth_url)
    query <- httr2::oauth_flow_auth_code_listen(redirect)
  } else {
    callback <- authorize(auth_url)
    if (!mcp_string(callback) || !identical(sub("\\?.*$", "", callback), redirect)) {
      stop("OAuth callback URL mismatch")
    }
    query <- mcp_http_url(callback)$query
  }
  if (anyDuplicated(names(query)) || !identical(query$state, state)) stop("OAuth state mismatch")
  if ((!is.null(query$iss) || isTRUE(meta$authorization_response_iss_parameter_supported)) &&
      !identical(query$iss, meta$issuer)) stop("OAuth response issuer mismatch")
  code <- httr2::oauth_flow_auth_code_parse(query, state)
  if (!mcp_nonempty(code)) stop("Missing authorization code")
  mcp_token(meta, credentials, list(grant_type = "authorization_code", code = code,
            redirect_uri = redirect, code_verifier = pkce$verifier, resource = discovery$resource$resource), dpop)
}

#' OAuth authorization for a remote MCP endpoint
#'
#' Supports protected-resource and authorization-server discovery, a pre-registered
#' client, Client ID Metadata Documents or dynamic registration, PKCE S256, issuer
#' checks, incremental scopes and refresh. Tokens are held in memory per endpoint.
#' Only use with a trusted server. Pin `issuer` for pre-registered credentials.
#'
#' @param client_id,client_secret Pre-registered client credentials, if any.
#' @param issuer Exact authorization server issuer URI.
#' @param metadata_url HTTPS URL of a client metadata document.
#' @param redirect_uri OAuth redirect URI. The default listener uses httpuv on loopback.
#' @param authorize Optional function taking the authorization URL and returning
#'   the full callback URL after user approval. Defaults to the interactive browser.
#' @param scope Optional space-delimited initial scopes.
#' @param grant Use `"authorization_code"` for an interactive user,
#'   `"client_credentials"` for a service account, `"jwt_bearer"` for
#'   workload identity federation, or `"enterprise"` for ID-JAG exchange.
#'   Noninteractive grants require both `client_id` and `issuer`.
#' @param private_key An openssl private key for private_key_jwt client
#'   authentication, used in place of a secret. Requires jose 3.0.0.
#' @param assertion A workload JWT or enterprise ID token, or a zero-argument
#'   function supplying one on demand.
#' @param idp Enterprise identity provider configuration with trusted `issuer`,
#'   `token_endpoint` (same origin), and `client_id`. The identity token goes
#'   only to this configured provider.
#' @param dpop Require ES256 DPoP-bound tokens, with an ephemeral key and
#'   separate nonce handling for authorization and resource servers. Requires jose 3.0.0.
#' @return A configuration for [create_mcp_http_client()].
#' @export
mcp_oauth <- function(client_id = NULL, client_secret = NULL, issuer = NULL,
                      metadata_url = NULL, redirect_uri = "http://127.0.0.1:1410/callback",
                      authorize = NULL, scope = NULL,
                      grant = "authorization_code",
                      private_key = NULL, assertion = NULL, idp = NULL, dpop = FALSE) {
  grant <- match.arg(grant, c("authorization_code", "client_credentials", "jwt_bearer", "enterprise"))
  code <- grant == "authorization_code"
  if (!is.logical(dpop) || length(dpop) != 1L || is.na(dpop)) stop("Invalid dpop option")
  if (dpop || !is.null(private_key)) mcp_jose()
  if (!code && !mcp_nonempty(client_id)) stop("Missing client_id")
  if (!is.null(private_key) && (!inherits(private_key, "key") ||
      !is.null(client_secret) || is.null(client_id))) stop("Invalid private_key configuration")
  if (grant %in% c("client_credentials", "enterprise") &&
      is.null(private_key) && !mcp_nonempty(client_secret)) stop("Missing client authentication")
  if (grant %in% c("jwt_bearer", "enterprise") &&
      !mcp_nonempty(assertion) && !is.function(assertion)) stop("Missing JWT assertion")
  if (grant == "enterprise") {
    if (!mcp_nonempty(idp$client_id) ||
        !identical(mcp_origin(idp$issuer), mcp_origin(idp$token_endpoint))) stop("Invalid IdP configuration")
    mcp_oauth_url(idp$token_endpoint, idp$issuer)
  }
  if (!is.null(client_id) && !mcp_nonempty(issuer)) stop("Pre-registered clients require an issuer")
  if (!is.null(client_secret) && !mcp_nonempty(client_id)) stop("Missing client_id")
  if (!is.null(authorize) && !is.function(authorize)) stop("authorize must be a function")
  mcp_http_url(redirect_uri, secure = TRUE)
  state <- new.env(parent = emptyenv())
  authorization <- function(url, method, target) {
    if (!identical(url, state$url) || is.null(state$grant)) return(NULL)
    if (as.numeric(Sys.time()) >= state$grant$expires - 5) {
      refresh <- state$grant$refresh_token
      if (is.null(refresh)) return(NULL)
      token <- tryCatch(mcp_token(state$discovery$as, state$client, list(
        grant_type = "refresh_token", refresh_token = refresh,
        resource = state$discovery$resource$resource), state$dpop), error = function(e) NULL)
      if (is.null(token)) return(NULL)
      token$refresh_token <- token$refresh_token %||% refresh
      state$grant <- token
    }
    value <- state$grant$access_token
    if (!dpop) return(list(Authorization = paste("Bearer", value)))
    list(Authorization = paste("DPoP", value),
         DPoP = mcp_dpop_proof(state$dpop, target, method, value))
  }
  save_nonce <- function(url, nonce) {
    if (dpop && identical(url, state$url) && mcp_nonempty(nonce)) state$dpop$rs_nonce <- nonce
  }
  challenge <- function(url, header, version) {
    discovery <- mcp_discover_oauth(url, header, issuer, code, identical(version, "2025-03-26"))
    meta <- discovery$as
    if (dpop && !is.null(meta$dpop_signing_alg_values_supported) &&
        !"ES256" %in% meta$dpop_signing_alg_values_supported) stop("Server lacks ES256 DPoP support")
    if (!code) {
      type <- if (grant == "client_credentials") grant else "urn:ietf:params:oauth:grant-type:jwt-bearer"
      if (!is.null(meta$grant_types_supported) && !type %in% meta$grant_types_supported) {
        stop("Grant not supported by issuer")
      }
      methods <- meta$token_endpoint_auth_methods_supported
      if (!is.null(methods) && !is.null(private_key) && !"private_key_jwt" %in% methods) {
        stop("Issuer does not support private_key_jwt")
      }
      if (!is.null(methods) && !is.null(client_secret) &&
          !any(c("client_secret_basic", "client_secret_post") %in% methods)) {
        stop("Issuer does not support configured client secret")
      }
    }
    if (!identical(meta$issuer, state$issuer) || !identical(url, state$url)) {
      state$client <- NULL
      state$grant <- NULL
      state$scopes <- scope
      if (dpop) state$dpop <- mcp_dpop_key()
    }
    state$url <- url
    state$issuer <- meta$issuer
    state$discovery <- discovery
    if (is.null(state$client)) {
      state$client <- if (is.null(client_id)) mcp_register(meta, redirect_uri, metadata_url) else
        list(client_id = client_id, client_secret = client_secret, private_key = private_key)
    }
    ask <- mcp_challenge_param(header, "scope") %||% scope %||%
      unlist(discovery$resource$scopes_supported)
    scopes <- c(state$scopes, state$grant$scope, ask)
    scopes <- unique(unlist(strsplit(scopes %||% character(), " +")))
    scopes <- scopes[nzchar(scopes)]
    if (!"offline_access" %in% meta$scopes_supported) scopes <- setdiff(scopes, "offline_access")
    state$scopes <- if (length(scopes)) paste(scopes, collapse = " ")
    state$grant <- NULL
    if (code) {
      state$grant <- mcp_authorization_code(discovery, state$client, redirect_uri,
                                           state$scopes, authorize, state$dpop)
    } else {
      params <- list(grant_type = type, resource = discovery$resource$resource)
      params$scope <- state$scopes
      if (grant != "client_credentials") {
        value <- if (is.function(assertion)) assertion() else assertion
        if (!mcp_nonempty(value)) stop("Missing JWT assertion")
        if (grant == "enterprise") {
          value <- mcp_enterprise_exchange(idp, value, meta$issuer, params$resource)
        }
        params$assertion <- value
      }
      state$grant <- mcp_token(meta, state$client, params, state$dpop)
    }
    invisible(NULL)
  }
  structure(list(authorization = authorization, challenge = challenge, save_nonce = save_nonce), class = "mcp_oauth")
}

mcp_enterprise_exchange <- function(idp, token, audience, resource) {
  type <- "urn:ietf:params:oauth:token-type:id-jag"
  resp <- mcp_http_request(idp$token_endpoint) |>
    httr2::req_body_form(grant_type = "urn:ietf:params:oauth:grant-type:token-exchange",
      requested_token_type = type, audience = audience, resource = resource,
      subject_token = token, subject_token_type = "urn:ietf:params:oauth:token-type:id_token",
      client_id = idp$client_id) |>
    httr2::req_timeout(15) |> httr2::req_perform()
  if (httr2::resp_status(resp) != 200L) stop("Identity provider exchange failed")
  result <- httr2::resp_body_json(resp, simplifyVector = FALSE)
  if (!identical(result$issued_token_type, type) || !mcp_nonempty(result$access_token)) {
    stop("Invalid identity assertion grant")
  }
  result$access_token
}
