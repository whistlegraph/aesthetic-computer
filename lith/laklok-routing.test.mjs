import assert from "node:assert/strict";
import { spawn, spawnSync } from "node:child_process";
import { once } from "node:events";
import { mkdir, mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { get } from "node:http";
import { createServer } from "node:net";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import test from "node:test";
import { setTimeout as delay } from "node:timers/promises";
import { brotliCompressSync } from "node:zlib";

test("laklok serves the public runtime with a single cache policy and Brotli sidecars", { timeout: 15000 }, async t => {
  const binary = process.env.CADDY_BIN || "caddy";
  if (spawnSync(binary, ["version"]).error?.code === "ENOENT") return t.skip("requires Caddy");
  const dir = await mkdtemp(join(tmpdir(), "laklok-routing-"));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const base = "/aesthetic.computer";
  const worker = base + "/lib/disk.worker.0123456789ab.mjs";
  const files = [
    [worker, "public, max-age=31536000, immutable"],
    [base + "/lib/deep/helper.mjs", "public, max-age=60, stale-while-revalidate=300"],
    [base + "/boot.mjs", "public, max-age=60, stale-while-revalidate=300"],
    [base + "/bios.mjs", "no-cache"],
    [base + "/disks/chat.mjs", "no-cache"],
    [base + "/lib/type.mjs", "no-cache"],
    ["/sw.js", "no-cache, no-store, must-revalidate"],
  ];
  const compressed = brotliCompressSync("runtime");
  for (const [path] of files) {
    await mkdir(dirname(join(dir, path)), { recursive: true });
    await writeFile(join(dir, path), "runtime");
    await writeFile(join(dir, path) + ".br", compressed);
  }
  const socket = createServer().listen(0, "127.0.0.1");
  await once(socket, "listening");
  const { port } = socket.address();
  await new Promise(resolve => socket.close(resolve));
  const source = await readFile(new URL("./Caddyfile", import.meta.url), "utf8");
  const headers = source.slice(source.indexOf("# --- Global performance headers"), source.indexOf("    @nft host"));
  const code = source.slice(source.indexOf("    @laklokCode {"), source.indexOf("    @mainspa host"))
    .replaceAll("/opt/ac/system/public", JSON.stringify(dir));
  const config = join(dir, "Caddyfile");
  await writeFile(config, `{
    admin off
    auto_https off
    persist_config off
  }
  http://:${port} {
    bind 127.0.0.1
    ${headers}
    ${code}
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
  const request = (path, host = "laklok.com") => new Promise((resolve, reject) => {
    get({ host: "127.0.0.1", port, path, headers: { host, "accept-encoding": "br" } }, async res => {
      const chunks = [];
      for await (const chunk of res) chunks.push(chunk);
      resolve({ headers: res.headersDistinct, body: Buffer.concat(chunks), status: res.statusCode });
    }).on("error", reject);
  });
  for (let i = 0; ; i++) {
    try { await request("/"); break; }
    catch (e) {
      if (i > 100 || caddy.exitCode !== null) throw new Error(logs || e.message);
      await delay(30);
    }
  }
  for (const [path, policy] of files) {
    const { headers, body, status } = await request(path);
    assert.equal(status, 200, path);
    assert.deepEqual(headers["cache-control"], [policy], path);
    assert.deepEqual(headers["content-encoding"], ["br"], path);
    assert.deepEqual(body, compressed, path);
  }
  assert.deepEqual((await request(worker + "?v=1", "www.laklok.com")).body, compressed);
  const missing = await request(worker.replace("0123456789ab", "999999999999"));
  assert.equal(missing.status, 404);
  assert.deepEqual(missing.headers["cache-control"], ["no-store"]);
  for (const path of ["/", "/laer-klokken", "/api/chat-messages", "/api/session.js", "/@me", base + "/lib/disk-worker-manifest.json"]) {
    assert.equal(String((await request(path)).body), "upstream", path);
  }
  assert.equal(String((await request(worker, "other.example")).body), "upstream");
});
