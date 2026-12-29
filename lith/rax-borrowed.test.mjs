import assert from "node:assert/strict";
import { spawn, spawnSync } from "node:child_process";
import { once } from "node:events";
import { mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { createServer as serve, get } from "node:http";
import { createServer } from "node:net";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";
import { setTimeout as delay } from "node:timers/promises";

// rax/world.mjs imports `../system/public/aesthetic.computer/lib/pmove.mjs`.
// Loaded from /rax/ on an AC page, the browser asks for that file outside
// /rax/; the proxy hands the request to rax's process under its prefix.
test("the library rax's renderer asks for outside /rax/ is answered by rax's process", { timeout: 15000 }, async t => {
  const binary = process.env.CADDY_BIN || "caddy";
  if (spawnSync(binary, ["version"]).error?.code === "ENOENT") return t.skip("requires Caddy");
  const dir = await mkdtemp(join(tmpdir(), "rax-borrowed-"));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const free = async () => {
    const socket = createServer().listen(0, "127.0.0.1");
    await once(socket, "listening");
    const { port } = socket.address();
    await new Promise(resolve => socket.close(resolve));
    return port;
  };
  const rax = serve((req, res) => res.end("rax " + req.url)).listen(await free(), "127.0.0.1");
  await once(rax, "listening");
  t.after(() => rax.close());
  const lith = serve((req, res) => res.end("lith")).listen(await free(), "127.0.0.1");
  await once(lith, "listening");
  t.after(() => lith.close());
  const port = await free();
  const source = await readFile(new URL("./Caddyfile", import.meta.url), "utf8");
  const rule = source.slice(source.indexOf("\t@rax_borrowed path"), source.indexOf("\t# rax has a process of its own"));
  assert.match(rule, /rewrite \* \/rax\{uri\}/);
  const config = join(dir, "Caddyfile");
  await writeFile(config, `{
    admin off
    auto_https off
    persist_config off
  }
  http://:${port} {
    bind 127.0.0.1
    ${rule.replaceAll("localhost:8786", "127.0.0.1:" + rax.address().port)}
    reverse_proxy /rax/* 127.0.0.1:${rax.address().port}
    reverse_proxy 127.0.0.1:${lith.address().port}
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
  const request = path => new Promise((resolve, reject) => {
    get({ host: "127.0.0.1", port, path }, async res => {
      const chunks = [];
      for await (const chunk of res) chunks.push(chunk);
      resolve(String(Buffer.concat(chunks)));
    }).on("error", reject);
  });
  for (let i = 0; ; i++) {
    try { await request("/"); break; }
    catch (e) {
      if (i > 100 || caddy.exitCode !== null) throw new Error(logs || e.message);
      await delay(30);
    }
  }
  assert.equal(await request("/system/public/aesthetic.computer/lib/pmove.mjs"), "rax /rax/system/public/aesthetic.computer/lib/pmove.mjs");
  assert.equal(await request("/rax/world.mjs"), "rax /rax/world.mjs");
  // Nothing else of the repository is reachable that way.
  assert.equal(await request("/system/public/aesthetic.computer/lib/disk.mjs"), "lith");
  assert.equal(await request("/system/netlify/functions/handle.mjs"), "lith");
  assert.equal(await request("/prompt"), "lith");
});
