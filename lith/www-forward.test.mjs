import assert from "node:assert/strict";
import { spawn, spawnSync } from "node:child_process";
import { once } from "node:events";
import { mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { get } from "node:http";
import { createServer } from "node:net";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";
import { setTimeout as delay } from "node:timers/promises";

test("a page opened on www.aesthetic.computer goes to the bare name, and nothing else moves", { timeout: 15000 }, async t => {
  const binary = process.env.CADDY_BIN || "caddy";
  if (spawnSync(binary, ["version"]).error?.code === "ENOENT") return t.skip("requires Caddy");
  const dir = await mkdtemp(join(tmpdir(), "www-forward-"));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const socket = createServer().listen(0, "127.0.0.1");
  await once(socket, "listening");
  const { port } = socket.address();
  await new Promise(resolve => socket.close(resolve));
  const source = await readFile(new URL("./Caddyfile", import.meta.url), "utf8");
  const rule = source.slice(source.indexOf("    @wwwacPage {"), source.indexOf("    # --- www.prompt.ac redirect ---"));
  assert.match(rule, /redir https:\/\/aesthetic\.computer\{uri\} 302/);
  const config = join(dir, "Caddyfile");
  await writeFile(config, `{
    admin off
    auto_https off
    persist_config off
  }
  http://:${port} {
    bind 127.0.0.1
    ${rule}
    handle {
      respond "upstream"
    }
  }`);
  const caddy = spawn(binary, ["run", "--config", config, "--adapter", "caddyfile"], { stdio: ["ignore", "ignore", "pipe"] });
  let logs = "";
  caddy.stderr.on("data", chunk => { logs += chunk; });
  t.after(async () => {
    if (caddy.exitCode !== null) return;
    const done = once(caddy, "exit");
    caddy.kill("SIGTERM");
    await done;
  });
  const page = { "sec-fetch-mode": "navigate" };
  const request = (path, { host = "www.aesthetic.computer", method = "GET", headers = page } = {}) => new Promise((resolve, reject) => {
    get({ host: "127.0.0.1", port, path, method, headers: { host, ...headers } }, async res => {
      const chunks = [];
      for await (const chunk of res) chunks.push(chunk);
      resolve({ status: res.statusCode, location: res.headers.location, body: String(Buffer.concat(chunks)) });
    }).on("error", reject);
  });
  for (let i = 0; ; i++) {
    try { await request("/"); break; }
    catch (e) {
      if (i > 100 || caddy.exitCode !== null) throw new Error(logs || e.message);
      await delay(30);
    }
  }
  // A page load moves, and keeps its piece, words and query.
  for (const path of ["/", "/prompt", "/@jeffrey/purrfait", "/1buts~sea", "/notepat?nogap"]) {
    const { status, location } = await request(path);
    assert.equal(status, 302, path);
    assert.equal(location, "https://aesthetic.computer" + path, path);
  }
  // The return from the hosted login finishes where the sign-in began.
  assert.equal((await request("/?code=abc&state=xyz")).body, "upstream");
  assert.equal((await request("/?error=access_denied&state=xyz")).body, "upstream");
  // Scripts, API calls and anything without a browser behind it stay.
  assert.equal((await request("/aesthetic.computer/boot.mjs", { headers: { "sec-fetch-mode": "cors" } })).body, "upstream");
  assert.equal((await request("/api/game-results", { headers: { "sec-fetch-mode": "same-origin" } })).body, "upstream");
  assert.equal((await request("/api/game-results", { headers: {} })).body, "upstream");
  assert.equal((await request("/api/handle", { method: "POST" })).body, "upstream");
  // The bare name and every other host are untouched.
  assert.equal((await request("/prompt", { host: "aesthetic.computer" })).body, "upstream");
  assert.equal((await request("/", { host: "www.notepat.com" })).body, "upstream");
});
