"""Drive the official interactive callback against the local synthetic user."""
import http.client
import os
import signal
import subprocess
import sys
from urllib.parse import parse_qs, urlsplit

issuer, port, resource, revision, out = sys.argv[1:]
callback = f"http://127.0.0.1:{int(port)}/callback"
client = "https://conformance.example.invalid/client.json"
if issuer != f"http://127.0.0.1:{urlsplit(issuer).port}":
    raise ValueError("Expected loopback issuer")


def get(url):
    target = urlsplit(url)
    conn = http.client.HTTPConnection("127.0.0.1", target.port, timeout=8)
    try:
        conn.request("GET", target.path + "?" + target.query)
        resp = conn.getresponse()
        resp.read()
        return resp.status, resp.getheader("Location", "")
    finally:
        conn.close()


def authorize(url):
    query = parse_qs(urlsplit(url).query)
    if query["client_id"] != [client] or query["redirect_uri"] != [callback]:
        raise ValueError("Unexpected registered client")
    if query["resource"] != [resource]:
        raise ValueError("Unexpected test resource")
    status, location = get(url)
    if status != 302 or not location.startswith(callback + "?"):
        raise ValueError(f"Authorization did not return registered redirect ({status})")
    if parse_qs(urlsplit(location).query)["state"] != query["state"]:
        raise ValueError("Callback state mismatch")
    get(location)


def timeout(*_):
    raise TimeoutError("Official authorization suite timed out")


signal.signal(signal.SIGALRM, timeout)
signal.alarm(60)
runner = os.environ.get("MCP_CONFORMANCE_BIN", "node_modules/.bin/conformance")
cmd = [runner, "authorization", "--url", issuer, "--client-id", client,
       "--port", port, "--resource", resource, "--spec-version", revision, "-o", out]
with subprocess.Popen(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True) as child:
    try:
        for line in child.stdout:
            print(line, end="", flush=True)
            if line.strip().startswith(issuer + "/authorize?"):
                authorize(line.strip())
        sys.exit(child.wait())
    finally:
        if child.poll() is None:
            child.terminate()
