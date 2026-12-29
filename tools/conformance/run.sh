#!/usr/bin/env bash
# Run from a checkout after installing aisdk.mcp and the test dependencies.
set -euo pipefail
umask 077
cd "$(dirname "$0")"
export R_LIBS="$(Rscript --vanilla -e 'cat(paste(.libPaths(), collapse=.Platform$path.sep))')"
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1
# Conformance logs can contain synthetic authorization codes. Keep them private.
out="$(mktemp -d "${TMPDIR:-/tmp}"/aisdk-conformance.XXXXXXXX)"
server_pid=""
auth_pid=""
stop_server() {
  if [[ -n "$server_pid" ]]; then
    kill "$server_pid" 2>/dev/null || true
    wait "$server_pid" 2>/dev/null || true
    server_pid=""
  fi
}
cleanup() {
  stop_server
  if [[ -n "$auth_pid" ]]; then
    kill "$auth_pid" 2>/dev/null || true
    wait "$auth_pid" 2>/dev/null || true
  fi
  rm -rf "$out"
}
trap cleanup EXIT
start_server() {
  local port="${RESOURCE_PORT:-$(Rscript --vanilla -e 'cat(httpuv::randomPort())')}"
  url="http://127.0.0.1:$port/mcp"
  local fixture="$1"
  shift
  Rscript --vanilla "$fixture" "$port" "$@" >"$out/server.log" 2>&1 &
  server_pid=$!
  for i in {1..100}; do
    if grep -q 'MCP HTTP server listening' "$out/server.log"; then return; fi
    if ! kill -0 "$server_pid" 2>/dev/null; then break; fi
    sleep 0.1
  done
  cat "$out/server.log"
  exit 1
}

start_server interop/server.R
(
  cd interop
  Rscript --vanilla client.R "$url"
  python3 python_client.py "$url"
  node ts_client.mjs "$url"
)
stop_server
start_server interop/server.R protected
Rscript --vanilla interop/protected.R "$url"
stop_server
start_server server.R
Rscript --vanilla extensions.R "$url"
runner=node_modules/.bin/conformance
"$runner" list >"$out/inventory.txt"
revisions=(2025-03-26 2025-06-18 2025-11-25 2026-07-28 draft)
run_suite() {
  local mode="$1" revision="$2"
  shift 2
  for role in server client; do
    args=(--url "$url")
    if [[ "$role" == client ]]; then args=(--command "Rscript --vanilla client.R"); fi
    dir="$out/$mode-$role-$revision"
    status=0
    "$runner" "$role" "${args[@]}" "$@" --timeout 90000 -o "$dir" >"$dir.log" 2>&1 || status=$?
    if ! kill -0 "$server_pid" 2>/dev/null; then cat "$out/server.log"; exit 1; fi
    node verify.mjs "$out" "$mode" "$role" "$revision"
    if ((status != 0)); then echo "Official runner exited with $status"; exit "$status"; fi
  done
}
for revision in 2025-11-25 2026-07-28; do
  run_suite required "$revision" --requirements "$revision"
done
# With --spec-version the runner excludes extensions. Run the default all
# suite too, so extensions introduced after the frozen releases are exercised.
run_suite all latest --suite all
for revision in "${revisions[@]}"; do
  run_suite all "$revision" --suite all --spec-version "$revision"
done
stop_server

read -r auth_port callback_port resource_port <<< "$(Rscript --vanilla -e '
  ports <- integer()
  while (length(ports) < 3) ports <- unique(c(ports, httpuv::randomPort()))
  cat(ports)')"
issuer="http://127.0.0.1:$auth_port"
Rscript --vanilla authorization.R "$auth_port" "$callback_port" "$resource_port" \
  "$out/public.json" >"$out/issuer.log" 2>&1 &
auth_pid=$!
for i in {1..100}; do
  if [[ -s "$out/public.json" ]]; then break; fi
  if ! kill -0 "$auth_pid" 2>/dev/null; then cat "$out/issuer.log"; exit 1; fi
  sleep 0.1
done
RESOURCE_PORT="$resource_port" start_server resource.R "$auth_port" "$out/public.json"
Rscript --vanilla dpop.R "$url" "$auth_port" "$callback_port"
for revision in "${revisions[@]}"; do
  dir="$out/all-authorization-$revision"
  status=0
  python3 authorization.py "$issuer" "$callback_port" "$url" "$revision" "$dir" >"$dir.log" 2>&1 || status=$?
  node verify.mjs "$out" all authorization "$revision"
  if ((status != 0)); then echo "Authorization tests failed"; exit "$status"; fi
done
node verify.mjs "$out" summary
