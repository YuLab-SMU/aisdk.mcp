import {randomUUID} from "node:crypto";
import {createServer} from "node:http";
import {McpServer} from "@modelcontextprotocol/sdk/server/mcp.js";
import {StdioServerTransport} from "@modelcontextprotocol/sdk/server/stdio.js";
import {StreamableHTTPServerTransport} from "@modelcontextprotocol/sdk/server/streamableHttp.js";
import * as z from "zod/v4";

const server = new McpServer({name: "ts-test", version: "1.0"});
server.registerTool("greet", {description: "greet", inputSchema: {name: z.string()}},
  async ({name}) => ({content: [{type: "text", text: "Hello " + name}]}));
server.registerTool("noop", {description: "noop", inputSchema: {}},
  async () => ({content: [{type: "text", text: "pong"}]}));

if (process.argv[2]) {
  const transport = new StreamableHTTPServerTransport({
    sessionIdGenerator: randomUUID, enableJsonResponse: process.argv[2] === "json"
  });
  await server.connect(transport);
  createServer((req, res) => transport.handleRequest(req, res))
    .listen(Number(process.argv[3]), "127.0.0.1", () => console.error("Ready"));
} else {
  await server.connect(new StdioServerTransport());
}
