test_that("machine credentials are bound to an issuer and enterprise IdP", {
  expect_error(mcp_oauth(grant = "client_credentials"), "client_id")
  expect_error(mcp_oauth("app", grant = "client_credentials"), "authentication")
  expect_error(mcp_oauth("app", "password", grant = "client_credentials"), "issuer")
  issuer <- "https://as.example.org"
  expect_error(mcp_oauth("app", issuer = issuer, grant = "jwt_bearer"), "assertion")
  expect_s3_class(mcp_oauth("app", issuer = issuer, grant = "jwt_bearer",
                            assertion = function() "workload"), "mcp_oauth")
  expect_s3_class(mcp_oauth("app", "secret", issuer, grant = "client_credentials"), "mcp_oauth")
  idp <- list(issuer = "https://idp.example.org", client_id = "enterprise",
              token_endpoint = "https://other.example.org/token")
  expect_error(mcp_oauth("app", "secret", issuer, grant = "enterprise", idp = idp,
                         assertion = "id-token"), "IdP")
  idp$token_endpoint <- "https://idp.example.org/token"
  expect_s3_class(mcp_oauth("app", "secret", issuer, grant = "enterprise", idp = idp,
                            assertion = function() "id-token"), "mcp_oauth")
  expect_error(mcp_oauth(dpop = NA), "Invalid")
  expect_error(mcp_http(issuer, list(DPoP = "conflict"), mcp_oauth(), 5), "conflicting")
})

test_that("a workload grant failure is terminal and has no fallback", {
  calls <- 0L
  testthat::local_mocked_bindings(
    mcp_discover_oauth = function(...) list(resource = list(resource = "https://rs.example.org"),
      as = list(issuer = "https://as.example.org",
                grant_types_supported = list("urn:ietf:params:oauth:grant-type:jwt-bearer"))),
    mcp_token = function(as_meta, client, params, dpop) {
      calls <<- calls + 1L
      expect_identical(params$grant_type, "urn:ietf:params:oauth:grant-type:jwt-bearer")
      expect_identical(params$assertion, "synthetic")
      stop("invalid_grant")
    })
  config <- mcp_oauth("app", issuer = "https://as.example.org", grant = "jwt_bearer",
                      assertion = function() "synthetic")
  expect_error(config$challenge("https://rs.example.org", "Bearer", mcp_modern), "invalid_grant")
  expect_identical(calls, 1L)
})

test_that("DPoP checks the proof against the token, nonce, method, key and target", {
  skip_if_not_installed("jose", "3.0.0")
  state <- mcp_dpop_key()
  state$as_nonce <- "challenge-A"
  state$rs_nonce <- "challenge-B"
  verifier <- mcp_dpop_verifier()
  url <- "https://example.org/mcp?query=value"
  proof <- mcp_dpop_proof(state, url, "POST", "access")
  verify <- function(token = "access", jkt = state$jkt, nonce = "challenge-B",
                     method = "POST", target = url) {
    verifier(proof, target, method, token, jkt, nonce)
  }
  expect_error(verify(token = "other"), "DPoP")
  expect_error(verify(jkt = "other"), "DPoP")
  expect_error(verify(nonce = "challenge-A"), "DPoP")
  expect_error(verify(method = "GET"), "DPoP")
  expect_error(verify(target = "https://example.org/other"), "DPoP")
  expect_identical(verify(target = "https://example.org/mcp"), state$jkt)
  expect_error(verify(), "DPoP")
  second <- mcp_dpop_proof(state, url, "POST", "access")
  expect_false(identical(second, proof))
  expect_identical(verifier(second, url, "POST", "access", state$jkt), state$jkt)
  grant <- mcp_dpop_proof(state, url, "POST")
  expect_error(verifier(grant, url, "POST", "access", state$jkt), "DPoP")
  expect_identical(verifier(grant, url, "POST", nonce = "challenge-A"), state$jkt)
  expect_error(verifier("bad", url, "POST"), "DPoP")
  old <- jose::jwt_encode_sig(jose::jwt_claim(jti = "expired", iat = 1L, htm = "POST",
    htu = mcp_htu(url)), state$key, header = list(typ = "dpop+jwt", jwk = state$jwk))
  expect_error(verifier(old, url, "POST"), "DPoP")
})

test_that("authorization codes are single use and bound to client, PKCE and resource", {
  skip_if_not_installed("jose", "3.0.0")
  issuer <- "https://issuer.example.org"
  resource <- "https://example.org/mcp"
  redirect <- "http://127.0.0.1:12345/callback"
  client <- list(client_id = "public", redirect_uris = list(redirect), token_endpoint_auth_method = "none")
  key <- openssl::ec_keygen("P-256")
  public <- as.list(key)$pubkey
  as <- mcp_authorization_server(issuer, resource, function(id) client,
    function(req, client, params) "user", key)
  pkce <- httr2::oauth_flow_auth_code_pkce()
  encode <- function(x) sub("^[^?]*[?]", "", httr2::url_modify(issuer, query = x))
  auth <- list(response_type = "code", resource = resource, redirect_uri = redirect,
    client_id = "public", code_challenge = pkce$challenge, code_challenge_method = "S256",
    scope = "read", state = "test")
  authorize <- function(p) as$call(list(PATH_INFO = "/authorize", REQUEST_METHOD = "GET",
                                        QUERY_STRING = encode(p)))
  expect_identical(authorize(c(auth, list(state = "again")))$status, 400L)
  invalid <- auth
  invalid$redirect_uri <- "https://example.org/other"
  expect_identical(authorize(invalid)$status, 400L)
  invalid <- auth
  invalid$code_challenge_method <- "plain"
  expect_identical(authorize(invalid)$status, 400L)
  result <- authorize(auth)
  expect_identical(result$status, 302L)
  callback <- httr2::url_parse(result$headers$Location)$query
  expect_identical(callback$state, auth$state)
  expect_identical(callback$iss, issuer)
  params <- list(code = callback$code, grant_type = "authorization_code",
                 client_id = "public", resource = resource, code_verifier = pkce$verifier,
                 redirect_uri = redirect)
  token <- function(p) as$call(list(PATH_INFO = "/token", REQUEST_METHOD = "POST",
    CONTENT_TYPE = "application/x-www-form-urlencoded",
    rook.input = list(read = function(n) charToRaw(encode(p)))))
  for (field in c("client_id", "resource", "code_verifier", "redirect_uri")) {
    invalid <- params
    invalid[[field]] <- paste0("invalid", invalid[[field]])
    expect_identical(token(invalid)$status, 400L)
  }
  response <- token(params)
  expect_identical(response$status, 200L)
  expect_identical(token(params)$status, 400L)
  access <- jsonlite::parse_json(response$body)$access_token
  validate <- mcp_access_token_validator(issuer, resource, public, "read")
  expect_identical(validate(access), "user")
  expect_false(mcp_access_token_validator(issuer, resource, public, "write")(access))
  expect_false(mcp_access_token_validator(resource, resource, public)(access))
  expect_false(mcp_access_token_validator(issuer, issuer, public)(access))
  expect_false(validate("not-a-token"))
})
