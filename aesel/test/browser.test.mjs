import test from "node:test";
import assert from "node:assert/strict";
import { mkdtemp, readdir, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { browserArgs, browserEnv, carriedPath, fetchLightpanda, lightpandaPath } from "../src/browser.mjs";
import { mcpConfig } from "../src/tool-config.mjs";
import { mcpServers } from "../src/mcp-client.mjs";

test("a Lightpanda download that fails its checksum is refused and leaves nothing behind", async () => {
  const home = await mkdtemp(join(tmpdir(), "aesel-browser-"));
  try {
    const fetcher = async () => new Response("not lightpanda");
    await assert.rejects(fetchLightpanda({ home, platform: "linux", arch: "x64", fetcher }), /checksum/);
    assert.deepEqual(await readdir(join(home, ".local/share/aesel/toolchains")), []);
  } finally { await rm(home, { recursive: true, force: true }); }
});

test("an unknown platform asks for lightpanda on PATH instead of guessing a build", async () => {
  await assert.rejects(fetchLightpanda({ platform: "win32", arch: "x64" }), /No Lightpanda .* win32-x64/);
});

test("without a download, a machine with no browser gets a plain refusal", async () => {
  const home = await mkdtemp(join(tmpdir(), "aesel-browser-"));
  try {
    await assert.rejects(lightpandaPath({ download: false, home, env: { PATH: "" } }), /not installed/);
    assert.match(carriedPath({ home }), /toolchains\/lightpanda-1\.0\.8\/lightpanda$/);
  } finally { await rm(home, { recursive: true, force: true }); }
});

test("the browser gets no secrets, no telemetry and no credential or file tools", () => {
  const env = browserEnv({ HOME: "/h", PATH: "/bin", AC_TOKEN: "secret", OPENAI_API_KEY: "secret" });
  assert.deepEqual(env, { HOME: "/h", PATH: "/bin", LIGHTPANDA_DISABLE_TELEMETRY: "true" });
  const tools = browserArgs()[browserArgs().indexOf("--tools") + 1].split(",");
  for (const name of ["getEnv", "login", "download", "save", "run"]) assert.ok(!tools.includes(name), name);
  assert.ok(tools.includes("goto") && tools.includes("markdown"));
});

test("engines get the browser server unless AESEL_BROWSER is off", () => {
  assert.ok(mcpConfig("/tmp").mcpServers.browser.args[0].endsWith("browser-mcp.mjs"));
  assert.equal(mcpConfig("/tmp", { AESEL_BROWSER: "off" }).mcpServers.browser, undefined);
});

test("Aesel's own loop (aesthetic, open) loads the browser first; a configured one wins", async () => {
  const home = await mkdtemp(join(tmpdir(), "aesel-browser-"));
  try {
    assert.ok(mcpServers(home, { home }).browser.args[0].endsWith("browser-mcp.mjs"));
    assert.equal(mcpServers(home, { home, environment: { AESEL_BROWSER: "off" } }).browser, undefined);
    const { writeFile } = await import("node:fs/promises");
    await writeFile(join(home, ".claude.json"), JSON.stringify({ mcpServers: { browser: { command: "mine" } } }));
    assert.equal(mcpServers(home, { home }).browser.command, "mine");
  } finally { await rm(home, { recursive: true, force: true }); }
});
