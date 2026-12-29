import assert from "node:assert/strict";
import {Client} from "@modelcontextprotocol/sdk/client/index.js";
import {StdioClientTransport} from "@modelcontextprotocol/sdk/client/stdio.js";
import {StreamableHTTPClientTransport} from "@modelcontextprotocol/sdk/client/streamableHttp.js";

for (const transport of [
  new StdioClientTransport({
    command: "Rscript", args: ["--vanilla", "server.R"], env: {R_LIBS: process.env.R_LIBS}
  }),
  new StreamableHTTPClientTransport(new URL(process.argv[2]))
]) {
  const client = new Client({name: "interop", version: "1"});
  try {
    await client.connect(transport);
    const page = await client.listTools();
    assert.deepEqual(page.tools.map(tool => tool.name), ["echo", "table"]);
    const next = await client.listTools({cursor: page.nextCursor});
    assert.deepEqual(next.tools.map(tool => tool.name), ["ask", "update"]);
    const echo = await client.callTool({name: "echo", arguments: {x: "hello"}});
    assert.equal(echo.content[0].text, "Got hello");
    const table = await client.callTool({name: "table"});
    assert.equal(table.structuredContent.rows[0].score, Math.PI);
    const resource = await client.readResource({uri: "test://static"});
    assert.equal(resource.contents[0].text, "resource");
  } finally {
    await client.close();
  }
}
console.log("PASS TypeScript client -> R (stdio, Streamable HTTP)");
