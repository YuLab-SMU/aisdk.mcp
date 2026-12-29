import sys

from mcp.server.fastmcp import FastMCP

mode = sys.argv[1] if len(sys.argv) > 1 else "stdio"
port = int(sys.argv[2]) if len(sys.argv) > 2 else 8000
app = FastMCP("interop", host="127.0.0.1", port=port, json_response=mode == "json")


@app.tool()
def add(a: int, b: int) -> int:
    """Add two integers."""
    return a + b


@app.tool()
def noop() -> str:
    """Say pong."""
    return "pong"


@app.tool()
def fail(text: str) -> str:
    """Return an expected test failure."""
    raise ValueError("test failure")


@app.resource("data://local/info")
def info() -> str:
    return "resource"


@app.prompt()
def greet(name: str) -> str:
    return f"Hello {name}"


app.run(transport=mode if mode in ("stdio", "sse") else "streamable-http")
