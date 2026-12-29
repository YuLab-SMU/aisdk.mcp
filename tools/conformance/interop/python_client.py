import asyncio
import math
import os
import sys

from mcp import ClientSession, StdioServerParameters
from mcp.client.stdio import stdio_client
from mcp.client.streamable_http import streamable_http_client


async def verify(streams):
    async with ClientSession(*streams[:2]) as session:
        init = await session.initialize()
        assert init.serverInfo.name == "r-interop"
        first = await session.list_tools()
        assert [tool.name for tool in first.tools] == ["echo", "table"]
        second = await session.list_tools(cursor=first.nextCursor)
        assert [tool.name for tool in second.tools] == ["ask", "update"]
        assert not second.nextCursor
        echo = await session.call_tool("echo", {"x": "hello"})
        assert echo.content[0].text == "Got hello"
        bad = await session.call_tool("echo", {"x": 42})
        assert bad.isError
        table = await session.call_tool("table")
        assert table.structuredContent["rows"][0]["score"] == math.pi
        prompt = await session.get_prompt("hello", {"name": "R"})
        assert prompt.messages[0].content.text == "Hello R"


async def main():
    child = StdioServerParameters(
        command="Rscript", args=["--vanilla", "server.R"],
        env={"R_LIBS": os.environ["R_LIBS"]},
    )
    async with stdio_client(child) as streams:
        await verify(streams)
    async with streamable_http_client(sys.argv[1]) as streams:
        await verify(streams)
    print("PASS Python client -> R (stdio, Streamable HTTP)")


asyncio.run(asyncio.wait_for(main(), 35))
