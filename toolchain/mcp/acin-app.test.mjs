import test from "node:test";
import assert from "node:assert/strict";
import { createServer } from "node:http";
import { createHmac } from "node:crypto";
import { createRequire } from "node:module";
import { execFile } from "node:child_process";
import { mkdtemp, mkdir, writeFile, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";
import { sign, parseKeys, pick, relayDoor } from "./acin-app.mjs";
import { AgentDoorRelay } from "../../session-server/agent-door.mjs";

const KEY = "ab".repeat(32);

test("an ask's signature is HMAC-SHA256 over verb, time and js, as the app checks it", () => {
  assert.equal(sign(KEY, "eval", 1765000000000, "return 1"),
    createHmac("sha256", KEY).update("eval\n1765000000000\nreturn 1").digest("hex"));
  assert.notEqual(sign(KEY, "eval", 1, "return 1"), sign(KEY, "eval", 2, "return 1"));
  assert.notEqual(sign(KEY, "eval", 1, "return 1"), sign("cd".repeat(32), "eval", 1, "return 1"));
});

test("keys are read a line each, with or without the app's name", () => {
  assert.deepEqual(parseKeys(`\n${KEY}\n${"CD".repeat(32)}  Jeffrey's MacBook Neo \nnot a key\n`),
    [{ key: KEY, name: null }, { key: "cd".repeat(32), name: "Jeffrey's MacBook Neo" }]);
});

test("the app is picked by name or id, and never without a key for it", () => {
  const apps = [{ id: "a1", name: "blueberry" }, { id: "b2", name: "neo" }];
  assert.throws(() => pick([], [{ key: KEY, name: null }]), /none of your apps/);
  assert.throws(() => pick(apps, [{ key: KEY, name: null }]), /more than one/);
  assert.throws(() => pick(apps, [{ key: KEY, name: null }], "frisbee"), /no one app/);
  assert.equal(pick(apps, [{ key: KEY, name: null }], "Neo").app.id, "b2");
  assert.equal(pick(apps, [{ key: KEY, name: null }], "a1").app.id, "a1");
  assert.equal(pick(apps, [{ key: "11".repeat(32), name: "neo" }, { key: KEY, name: "blueberry" }], "blueberry").key, KEY);
  assert.throws(() => pick(apps, [{ key: KEY, name: "blueberry" }], "neo"), /no relay key for neo/);
});

// The real relay on a real socket, Auth0 stood in for, and an app that
// checks the signature as the Mac app does.
test("through the relay: same user answered, another user's agent and a wrong key refused", async () => {
  const { WebSocketServer, WebSocket: AppSocket } = createRequire(
    fileURLToPath(new URL("../../session-server/package.json", import.meta.url)))("ws");
  const door = new AgentDoorRelay({ verify: async (t) => ({ tokA: { sub: "A" }, tokB: { sub: "B" } })[t] || null });
  const wss = new WebSocketServer({ port: 0, host: "127.0.0.1" });
  wss.on("connection", (ws, req) => { if (!door.handleConnection(ws, req)) ws.close(); });
  await new Promise((r) => wss.on("listening", r));
  const server = `ws://127.0.0.1:${wss.address().port}/agent-door`;

  const app = new AppSocket(server);
  const ran = [];
  const seated = new Promise((r) => app.on("message", (data) => {
    const { type, content } = JSON.parse(data);
    if (type === "door:welcome") return app.send(JSON.stringify({ type: "door:hello", content: { role: "app", token: "tokA", name: "blueberry" } }));
    if (type === "door:ready") return r();
    const good = content.mac === sign(KEY, content.verb, content.at, content.js);
    if (good) ran.push(content.js);
    const answer = !good ? { ok: false, error: "refused" }
      : content.verb === "shot" ? { ok: true, png: Buffer.from("\x89PNG", "latin1").toString("base64") }
      : { ok: true, value: 2 };
    app.send(JSON.stringify({ type: "door:answer", content: { ask: content.ask, ...answer } }));
  }));
  await seated;

  try {
    const keys = [{ key: KEY, name: null }];
    assert.deepEqual(await relayDoor({ action: "eval", js: "return 1 + 1", token: "tokA", keys, server }), { ok: true, value: 2 });
    const shot = await relayDoor({ action: "shot", token: "tokA", keys, server });
    assert.equal(shot.png.subarray(0, 4).toString("latin1"), "\x89PNG");

    await assert.rejects(relayDoor({ action: "eval", js: "return 1", token: "tokB", keys, server }), /none of your apps/);
    await assert.rejects(relayDoor({ action: "eval", js: "return 1", token: "stolen", keys, server }), /refused ~\/\.ac-token/);
    assert.deepEqual(await relayDoor({ action: "eval", js: "return document.cookie", token: "tokA", keys: [{ key: "00".repeat(32), name: null }], server }),
      { ok: false, error: "refused" });
    assert.deepEqual(ran, ["return 1 + 1", ""]);
  } finally {
    app.close();
    await new Promise((r) => wss.close(r));
  }
});

// The door itself: a card outlives its app, so the one whose port answers is used.
test("of two cards, the door that answers is the one knocked on", async () => {
  const home = await mkdtemp(join(tmpdir(), "acin-app-test-"));
  const asked = [];
  const live = createServer((req, res) => {
    asked.push([req.method, req.url, req.headers.authorization]);
    if (req.headers.authorization !== "Bearer live-secret") { res.writeHead(403); return res.end("{}"); }
    if (req.url === "/hello") { res.writeHead(404); return res.end("{}"); } // An app older than /hello.
    let body = "";
    req.on("data", (d) => (body += d)).on("end", () => res.end(JSON.stringify({ ok: true, url: "live", body })));
  });
  const dead = createServer();
  await Promise.all([live, dead].map((s) => new Promise((r) => s.listen(0, "127.0.0.1", r))));
  const deadPort = dead.address().port;
  await new Promise((r) => dead.close(r));
  const container = join(home, "Library/Containers/aesthetic.computer/Data");
  await mkdir(container, { recursive: true });
  const knock = (...args) => new Promise((resolve, reject) => {
    const child = execFile(process.execPath, [fileURLToPath(new URL("./acin-app.mjs", import.meta.url)), ...args],
      { env: { ...process.env, HOME: home, AC_DOOR_KEY: "" } }, (error, stdout) => {
        try { resolve(JSON.parse(stdout)); } catch { reject(error || new Error(stdout)); }
      });
    child.stdin.end();
  });
  try {
    assert.match((await knock("info")).error, /^no door/);
    // The home card is stale; the container's is the running app's.
    await writeFile(join(home, ".ac-claude-in.json"), JSON.stringify({ port: deadPort, secret: "old-secret" }));
    await writeFile(join(container, ".ac-claude-in.json"), JSON.stringify({ port: live.address().port, secret: "live-secret" }));
    assert.equal((await knock("info")).url, "live");
    assert.equal((await knock("eval", "return 'it''s'")).body, "return 'it''s'");
    // A card whose secret the port's owner refuses is passed over as well.
    await writeFile(join(home, ".ac-claude-in.json"), JSON.stringify({ port: live.address().port, secret: "wrong" }));
    assert.equal((await knock("info")).url, "live");
    assert.ok(asked.every(([, , auth]) => auth === "Bearer live-secret" || auth === "Bearer wrong"));
  } finally {
    await new Promise((r) => live.close(r));
    await rm(home, { recursive: true, force: true });
  }
});
