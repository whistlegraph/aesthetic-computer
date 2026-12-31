import { test } from "node:test";
import assert from "node:assert/strict";
import { chmodSync, mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { execFileSync } from "node:child_process";
import { mcpServers } from "../src/mcp-client.mjs";

function fixture(t) {
  const home = mkdtempSync(join(tmpdir(), "nccd-aesel-"));
  t.after(() => rmSync(home, { recursive: true, force: true }));
  const cwd = join(home, "work");
  const dir = join(home, ".config/aesel");
  const file = join(dir, "nccd/.mcp.json");
  const command = join(home, "Test Club.app/Contents/MacOS/NCCd");
  const environment = { AESEL_CONFIG_DIR: dir, AESEL_BROWSER: "off" };
  const write = (file, spec) => writeFileSync(file, JSON.stringify({ mcpServers: { "nccd-mcp": spec } }));
  mkdirSync(cwd);
  mkdirSync(dirname(command), { recursive: true });
  mkdirSync(dirname(file), { recursive: true });
  writeFileSync(command, "");
  chmodSync(command, 0o700);
  const read = () => mcpServers(cwd, { home, environment })["nccd-mcp"];
  return { home, cwd, environment, file, command, read, write };
}

test("NCCd link is optional, stdio only and lower priority than explicit registrations", t => {
  const { home, cwd, file, command, read, write } = fixture(t);
  assert.equal(read(), undefined);
  write(file, { command, args: ["--mcp"], env: { EXTRA: "ignored" }, url: "https://example.invalid" });
  assert.deepEqual(read(), { command, args: ["--mcp"], root: cwd });
  write(join(home, ".claude.json"), { command: "personal" });
  assert.equal(read().command, "personal");
  write(join(cwd, ".mcp.json"), { command: "project" });
  assert.equal(read().command, "project");
});

test("ignore damaged, moved or non-NCCd links", t => {
  const { file, command, read, write } = fixture(t);
  writeFileSync(file, "{");
  assert.equal(read(), undefined);
  for (const spec of [
    { command: "node", args: ["--mcp"] },
    { command, args: ["--mcp-read", "status"] },
    { command: command.slice(1), args: ["--mcp"] },
    { command, args: ["--mcp", "extra"] },
  ]) {
    write(file, spec);
    assert.equal(read(), undefined);
  }
  write(file, { command, args: ["--mcp"] });
  rmSync(command);
  assert.equal(read(), undefined);
});

test("Aesel discovers the bundled server and calls only the requested local reader", t => {
  const { home, cwd, environment, file, command, write } = fixture(t);
  const server = fileURLToPath(new URL("../../slab/nccd/mcp/server.mjs", import.meta.url));
  // Exercise the real stdio server. Replace only the signed Mac executable,
  // and isolate the client from the developer's home and MCP registrations.
  writeFileSync(command, [
    "#!/bin/sh",
    'if [ "$1" = --mcp ]; then exec "$NODE" "$SERVER"; fi',
    'test "$1" = --mcp-read || exit 1',
    'case "$2" in',
    'status) echo \'{"circles":["Sample"],"signalLinked":true,"wikiSessionStored":false}\' ;;',
    'local-new) echo \'[{"circle":"Sample","count":0,"partial":false,"messages":[]}]\' ;;',
    '*) exit 1 ;;',
    'esac',
  ].join("\n"));
  write(file, { command, args: ["--mcp"] });
  const module = new URL("../src/mcp-client.mjs", import.meta.url);
  const client = [
    'import { McpTools } from ' + JSON.stringify(module.href) + ';',
    'import assert from "node:assert/strict";',
    'const tools = new McpTools(process.cwd());',
    'try {',
    '  assert.match((await tools.tools())[0].description, /nccd-mcp__status/);',
    '  const list = await tools.call("mcp_tools", { server: "nccd-mcp" });',
    '  assert.match(list, /nccd-mcp__transcript/);',
    '  const call = async name => JSON.parse(await tools.call("mcp_call", { tool: "nccd-mcp__" + name, arguments: { localOnly: true } }));',
    '  const status = await call("status");',
    '  assert.deepEqual(status.nccd.circles, ["Sample"]);',
    '  assert.equal("forgejo" in status, false);',
    '  const recent = await call("new");',
    '  assert.equal(recent.signal[0].circle, "Sample");',
    '  assert.equal("forgejo" in recent, false);',
    '} finally { tools.close(); }',
  ].join("\n");
  execFileSync(process.execPath, ["--input-type=module", "-e", client], {
    cwd, timeout: 20000,
    env: { ...environment, PATH: process.env.PATH, HOME: home, NODE: process.execPath, SERVER: server,
      NCCD_APP: dirname(dirname(dirname(command))) },
  });
});
