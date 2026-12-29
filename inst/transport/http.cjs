// HTTP framing only. R owns all MCP state, authorization and dispatch.
// Bodies travel as strings so JSON numbers never round-trip through JavaScript.
'use strict';
const http = require('node:http');
const readline = require('node:readline');
const [host, port, limit] = process.argv.slice(2);
const pending = new Map();
let next = 0;
const send = value => process.stdout.write(JSON.stringify(value) + '\n');
const server = http.createServer({requestTimeout: 30000, headersTimeout: 10000}, (req, res) => {
  if (pending.size >= 256) {
    res.writeHead(503).end();
    return;
  }
  const key = String(++next);
  pending.set(key, res);
  res.once('close', () => {
    pending.delete(key);
    if (!res.writableEnded) send({closed: key});
  });
  let size = 0;
  const chunks = [];
  req.on('data', chunk => {
    size += chunk.length;
    if (size <= Number(limit)) chunks.push(chunk);
    else if (!res.writableEnded) res.writeHead(413).end();
  });
  req.on('error', () => res.destroy());
  req.on('end', () => {
    if (res.destroyed || res.writableEnded) return;
    send({key, path: req.url.split('?')[0], method: req.method,
          headers: req.headers, body: Buffer.concat(chunks).toString('utf8')});
  });
});
server.on('error', err => { send({error: err.message}); process.exitCode = 1; });
server.listen(Number(port), host, () => send({ready: server.address().port}));
readline.createInterface({input: process.stdin, crlfDelay: Infinity})
  .on('close', () => { server.close(); server.closeAllConnections(); })
  .on('line', line => {
    const msg = JSON.parse(line);
    const res = pending.get(msg.key);
    if (!res || res.destroyed || res.writableEnded) return;
    if (!res.headersSent) {
      res.writeHead(msg.status, msg.headers);
      res.flushHeaders();
    }
    if (msg.end) res.end(msg.body);
    else if (res.writableLength > Number(limit)) res.destroy();
    else res.write(msg.body);
  });
