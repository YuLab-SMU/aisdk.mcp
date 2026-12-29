mcp_jose <- function() {
  if (!requireNamespace("jose", quietly = TRUE) || utils::packageVersion("jose") < "3.0.0") {
    stop("Install jose >= 3.0.0 to use DPoP or private_key_jwt")
  }
}

mcp_s256 <- function(text) {
  jose::base64url_encode(openssl::sha256(charToRaw(enc2utf8(text))))
}

mcp_jkt <- function(jwk) {
  # RFC 7638 requires lexicographic key order and no optional fields.
  mcp_s256(as.character(mcp_serialize(jwk[c("crv", "kty", "x", "y")])))
}

mcp_dpop_key <- function() {
  mcp_jose()
  state <- new.env(parent = emptyenv())
  state$key <- openssl::ec_keygen("P-256")
  state$jwk <- jsonlite::parse_json(jose::write_jwk(as.list(state$key)$pubkey))
  state$jkt <- mcp_jkt(state$jwk)
  state
}

mcp_htu <- function(url) {
  u <- mcp_http_url(url, secure = TRUE)
  u$hostname <- tolower(u$hostname)
  if (!nzchar(u$path)) u$path <- "/"
  u$query <- list()
  httr2::url_build(u)
}

mcp_dpop_proof <- function(state, url, method, token = NULL) {
  nonce <- if (is.null(token)) state$as_nonce else state$rs_nonce
  claim <- jose::jwt_claim(jti = mcp_random_id(), htu = mcp_htu(url), htm = method,
    iat = floor(as.numeric(Sys.time())), nonce = nonce,
    ath = if (!is.null(token)) mcp_s256(token))
  jose::jwt_encode_sig(claim, state$key, header = list(typ = "dpop+jwt", jwk = state$jwk))
}

#' Verify DPoP proofs on a single authorization or resource server
#'
#' Creates a verifier for ES256 with a bounded, in-memory replay cache.
#' Share one instance across requests. Multi-process deployments need a shared
#' replay cache at the gateway. Supply the actual public target URL and method.
#' At a resource endpoint supply both the access token and the `cnf.jkt` of the
#' independently validated token. At a token endpoint the returned thumbprint
#' can be used to bind a newly issued token.
#' @param window Accepted clock skew in seconds on either side of server time.
#' @param capacity Maximum number of live proof identifiers.
#' @return A function accepting `proof`, `url`, `method` and optional
#'   `token`, `jkt` and `nonce` arguments. Returns the JWK thumbprint on
#'   success and raises an error on failure.
#' @export
mcp_dpop_verifier <- function(window = 60, capacity = 10000L) {
  mcp_jose()
  mcp_check_timeout(window)
  stopifnot(mcp_id(capacity), is.numeric(capacity), capacity > 0)
  seen <- new.env(parent = emptyenv(), hash = TRUE)
  sweep <- 0
  function(proof, url, method, token = NULL, jkt = NULL, nonce = NULL) {
    reject <- function() stop("Invalid DPoP proof", call. = FALSE)
    if (!mcp_nonempty(proof) || nchar(proof) > 16384L ||
        !grepl("^[a-zA-Z0-9_-]+\\.[a-zA-Z0-9_-]+\\.[a-zA-Z0-9_-]+$", proof)) reject()
    parts <- strsplit(proof, ".", fixed = TRUE)[[1L]]
    decode <- function(x) {
      text <- rawToChar(jose::base64url_decode(x))
      obj <- jsonlite::parse_json(text, simplifyVector = FALSE)
      if (!mcp_is_object(obj) || anyDuplicated(names(obj))) reject()
      obj
    }
    header <- decode(parts[1L])
    key <- header$jwk
    if (!identical(header$alg, "ES256") || !identical(header$typ, "dpop+jwt") ||
        !is.null(header$crit) || !is.null(header$b64) ||
        !mcp_is_object(key) || anyDuplicated(names(key)) ||
        !identical(key$kty, "EC") || !identical(key$crv, "P-256") ||
        !is.null(key[["d"]]) || !mcp_string(key$x) || !mcp_string(key$y) ||
        !all(grepl("^[a-zA-Z0-9_-]{43}$", c(key$x, key$y)))) reject()
    pub <- jose::read_jwk(as.character(mcp_serialize(key[c("crv", "kty", "x", "y")])))
    sig <- jose::base64url_decode(parts[3L])
    if (length(sig) != 64L) reject()
    der <- openssl::ecdsa_write(sig[1:32], sig[33:64])
    data <- charToRaw(paste(parts[1:2], collapse = "."))
    if (!isTRUE(openssl::signature_verify(data, der, openssl::sha256, pub))) reject()
    thumb <- mcp_jkt(key)
    claim <- decode(parts[2L])
    now <- as.numeric(Sys.time())
    if (!identical(claim$htm, method) || !identical(claim$htu, mcp_htu(url)) ||
        !mcp_nonempty(claim$jti) || !is.numeric(claim$iat) || !mcp_id(claim$iat) ||
        abs(claim$iat - now) > window ||
        (!is.null(jkt) && !identical(thumb, jkt)) ||
        (!is.null(token) && (!mcp_nonempty(jkt) || !mcp_nonempty(token) ||
                           !identical(claim$ath, mcp_s256(token))))) reject()
    if (!is.null(nonce) && !identical(claim$nonce, nonce)) {
      rlang::abort("DPoP nonce required", class = "mcp_dpop_nonce")
    }
    if (now >= sweep) {
      keys <- ls(seen, all.names = TRUE)
      expired <- keys[vapply(keys, function(k) seen[[k]] < now, logical(1))]
      if (length(expired)) rm(list = expired, envir = seen)
      sweep <<- now + 1
    }
    replay <- paste0(thumb, ".", mcp_s256(claim$jti))
    if (!is.null(seen[[replay]]) || length(seen) >= capacity) reject()
    seen[[replay]] <- claim$iat + window
    thumb
  }
}
