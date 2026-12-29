// Check the installed runner's inventory, including unscored and pending tests.
// Persist only names and counts. Raw logs may contain synthetic credentials.
import {readFileSync, readdirSync, writeFileSync} from "node:fs";
import {join} from "node:path";
import {parse} from "yaml";

const [root, mode, role, revision] = process.argv.slice(2);
const read = file => readFileSync(file, "utf8");
const pkg = "node_modules/@modelcontextprotocol/conformance/";
const version = JSON.parse(read(pkg + "package.json")).version;
const inventory = {server: new Map(), client: new Map(), authorization: new Map()};
let section;
for (const line of read(join(root, "inventory.txt")).split(/\r?\n/)) {
  if (line.startsWith("Server scenarios")) section = inventory.server;
  else if (line.startsWith("Client scenarios")) section = inventory.client;
  else if (line.startsWith("Authorization server scenarios")) section = inventory.authorization;
  else if (line.trim()) {
    const match = line.match(/^\s*- (\S+) \[([^\]]+)\]$/);
    if (!match || !section || section.has(match[1])) throw Error("Invalid inventory row " + line);
    section.set(match[1], match[2].split(","));
  }
}
if (Object.values(inventory).some(map => !map.size)) throw Error("Incomplete inventory");

if (mode === "summary") {
  const runs = readdirSync(root).filter(x => x.endsWith(".summary.json"))
    .map(x => JSON.parse(read(join(root, x))));
  const catalog = [];
  for (const [leg, scenarios] of Object.entries(inventory)) {
    for (const [name, versions] of scenarios) {
      const tests = runs.filter(r => r.role === leg).flatMap(r => r.scenarios.filter(x => x.name === name));
      if (!tests.length) throw Error("Unexercised scenario " + leg + "/" + name);
      catalog.push({role: leg, name, versions, passed: tests.some(t => t.success > 0)});
    }
  }
  const count = catalog.filter(s => s.passed).length;
  const total = runs.reduce((n, r) => n + r.scenarios.reduce((k, s) => k + s.success, 0), 0);
  console.log("Official conformance", version, "|", catalog.length, "unique scenarios run |",
    count, "passed |", catalog.length - count, "without assertions |", total, "successful checks across runs");
  for (const item of catalog.filter(s => !s.passed)) console.log("SKIPPED by upstream", item.role, item.name);
  const file = process.env.MCP_CONFORMANCE_REPORT;
  if (file) writeFileSync(file, JSON.stringify({version, catalog, runs}, null, 2) + "\n");
  process.exit(0);
}

let expected, required = [];
if (mode === "required") {
  const manifest = parse(read(pkg + "requirements/" + revision + ".yaml"));
  required = manifest[role];
  expected = [...required, ...manifest.not_scored.filter(s => s.leg === role).map(s => s.scenario)];
} else {
  expected = [...inventory[role]].filter(([, tags]) => revision === "latest"
    ? tags.includes("2026-07-28") || tags.includes("extension")
    : tags.includes(revision)).map(([name]) => name);
}
const dir = join(root, [mode, role, revision].join("-"));
const results = new Map();
for (const path of readdirSync(dir, {recursive: true})) {
  if (!path.endsWith("/checks.json")) continue;
  let name = path.replace(/-\d{4}-\d\d-\d\dT[^/]+\/checks\.json$/, "");
  if (role === "server") name = name.replace(/^server-/, "");
  if (role === "authorization") name = name.replace(/^authorization-server-/, "");
  if (results.has(name) || !expected.includes(name)) throw Error("Duplicate or unexpected scenario " + name);
  results.set(name, JSON.parse(read(join(dir, path))));
}
if (!expected.length || expected.length !== new Set(expected).size) throw Error("Invalid expected scenario set");
const scenarios = [];
for (const name of expected) {
  const checks = results.get(name);
  if (!checks?.length) throw Error("Empty or missing result for " + name);
  const success = checks.filter(c => c.status === "SUCCESS").length;
  const skipped = checks.filter(c => c.status === "SKIPPED").map(c => c.id);
  const bad = checks.filter(c => !["SUCCESS", "INFO", "SKIPPED"].includes(c.status));
  // In 0.2.0 the upstream scenario returns only one skip, unconditionally.
  // extensions.R verifies the actual notifications on subscriptions/listen.
  const paused = version === "0.2.0" && role === "server" && name === "tasks-status-notifications" &&
    checks.length === 1 && skipped[0] === name && !required.includes(name);
  if (bad.length || (!paused && (!success || skipped.length))) {
    console.error("FAIL", role, revision, name, bad.map(x => x.id), "skips", skipped);
    process.exitCode = 1;
  }
  scenarios.push({name, required: required.includes(name), success, skipped,
                  info: checks.filter(c => c.status === "INFO").length});
}
if (!process.exitCode) {
  writeFileSync(dir + ".summary.json", JSON.stringify({mode, role, revision, scenarios}));
  console.log(mode, role, revision, "|", scenarios.length, "scenarios |",
    required.length, "required |", scenarios.reduce((n, x) => n + x.success, 0), "successful checks |",
    scenarios.reduce((n, x) => n + x.skipped.length, 0), "skipped");
}
