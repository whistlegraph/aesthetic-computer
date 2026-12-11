import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { mkdtempSync, readFileSync, readdirSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";
import { BLOB_MAX, KEY_WORDS, keyToPhrase, openPersonMemory, phraseToKey } from "../src/person-memory.mjs";
import { createMemorySync } from "../src/memory-sync.mjs";
import { MISMATCH, keyNotice, memoryCommand, memoryStatus, sessionMemory } from "../src/memory-context.mjs";

function home(t) {
  const dir = mkdtempSync(join(tmpdir(), "aesel-memory-sync-"));
  t.after(() => rm(dir));
  return dir;
}
const rm = (dir) => rmSync(dir, { recursive: true, force: true });

// The contract of /api/aesel-memory, in process: one person's records.
function fakeServer({ cap = 8000, page = 500 } = {}) {
  let records = new Map(), seq = 0, keyCheck = null, epoch = 1;
  const calls = [];
  const json = (status, body) => ({ status, ok: status >= 200 && status < 300, json: async () => body });
  async function fetch(url, { method = "GET", headers = {}, body } = {}) {
    const address = new URL(url);
    calls.push({ method, url, body: body ? JSON.parse(body) : null, auth: headers.Authorization });
    if (headers.Authorization !== "Bearer token") return json(401, { error: "unauthorized" });
    if (method === "GET") {
      const since = Number(address.searchParams.get("since") || 0), limit = Math.min(page, Number(address.searchParams.get("limit") || 200));
      const all = [...records.values()].filter((record) => record.seq > since).sort((a, b) => a.seq - b.seq);
      const slice = all.slice(0, limit);
      return json(200, {
        records: slice.map((record) => (record.deleted ? { id: record.id, seq: record.seq, deleted: true } : { id: record.id, seq: record.seq, blob: record.blob })),
        cursor: slice.length ? slice.at(-1).seq : since, more: all.length > slice.length, keyCheck, epoch,
        count: [...records.values()].filter((record) => !record.deleted).length,
      });
    }
    const data = JSON.parse(body || "{}");
    if (method === "POST") {
      if (keyCheck && data.keyCheck !== keyCheck) return json(409, { error: "key-mismatch" });
      if (new Set(data.records.map((record) => record.id)).size !== data.records.length) return json(400, { error: "repeated id" });
      for (const record of data.records) assert.ok(record.blob.length <= BLOB_MAX, "blob over the limit");
      const live = [...records.values()].filter((record) => !record.deleted).length;
      const fresh = data.records.filter((record) => !records.has(record.id));
      if (live + fresh.length > cap) return json(413, { error: "full", count: live, cap });
      keyCheck = data.keyCheck;
      for (const record of fresh) records.set(record.id, { id: record.id, blob: record.blob, seq: ++seq });
      return json(200, { accepted: fresh.length, cursor: seq, keyCheck, epoch });
    }
    if (method === "DELETE") {
      if (data.all) { records = new Map(); keyCheck = null; epoch++; return json(200, { removed: 0, cursor: 0, epoch }); }
      let removed = 0;
      for (const id of data.ids) { const record = records.get(id); if (record && !record.deleted) { records.set(id, { id, deleted: true, seq: ++seq }); removed++; } }
      return json(200, { removed, cursor: seq });
    }
    return json(405, {});
  }
  return { fetch, calls, get records() { return records; }, get keyCheck() { return keyCheck; }, stored: () => [...records.values()].filter((record) => !record.deleted) };
}

const device = (dir, server, owner = "auth0|amy") => {
  const memory = openPersonMemory({ home: dir, owner, handle: "amy" });
  const sync = createMemorySync({ memory, token: async () => "token", site: "https://example.test", fetch: server.fetch, pushDelay: 5 });
  return { memory, sync };
};
const texts = (memory) => memory.recall("heron reeds olive clock chime lowercase titles pond", { limit: 20 }).map((hit) => hit.text).sort();

test("the key list is 256 plain words and a phrase carries the key with a checksum", () => {
  assert.equal(KEY_WORDS.length, 256);
  assert.equal(new Set(KEY_WORDS).size, 256);
  for (const word of KEY_WORDS) assert.match(word, /^[a-z]{2,8}$/);
  const secret = Buffer.from(Array.from({ length: 32 }, (_, index) => (index * 37 + 11) % 256));
  const phrase = keyToPhrase(secret);
  assert.equal(phrase.split(" ").length, 34);
  assert.deepEqual(phraseToKey(phrase), secret);
  assert.deepEqual(phraseToKey(phrase.toUpperCase().replaceAll(" ", " - ")), secret);
  const list = phrase.split(" ");
  const swapped = [list[1], list[0], ...list.slice(2)].join(" ");
  assert.throws(() => phraseToKey(swapped), /do not add up/);
  assert.throws(() => phraseToKey(list.slice(1).join(" ")), /34 words/);
  assert.throws(() => phraseToKey([...list.slice(0, 33), "zzz"].join(" ")), /not a memory key word/);
});

test("ids are keyed: two people give the same words different ids, and neither is a plain hash", (t) => {
  const dir = home(t);
  const amy = openPersonMemory({ home: dir, owner: "auth0|amy" }), bo = openPersonMemory({ home: dir, owner: "auth0|bo" });
  const a = amy.remember({ sessionId: "s", role: "user", text: "yes" }).id, b = bo.remember({ sessionId: "s", role: "user", text: "yes" }).id;
  assert.match(a, /^t[0-9a-f]{14}$/);
  assert.notEqual(a, b);
  for (const guess of ["yes", "user\nyes", "user\nYes"]) assert.ok(!a.includes(createHash("sha256").update(guess).digest("hex").slice(0, 14)));
  assert.notEqual(amy.keyCheck, bo.keyCheck);
  assert.match(amy.keyCheck, /^[0-9a-f]{16}$/);
  assert.equal(amy.fingerprint.split(" ").length, 3);
  assert.equal(readdirSync(join(dir, ".config", "aesel", "memory-keys")).length, 2);
  // The same person on a reopened store gets the same id and keeps one copy.
  const again = openPersonMemory({ home: dir, owner: "auth0|amy" });
  assert.equal(again.remember({ sessionId: "s2", role: "user", text: "yes" }), null);
});

test("two devices with the same key converge, forget travels, and the server only holds ciphertext", async (t) => {
  const server = fakeServer({ page: 2 });
  const one = device(home(t), server), two = device(home(t), server);
  two.memory.adoptKey(one.memory.keyPhrase());
  assert.equal(two.memory.keyCheck, one.memory.keyCheck);
  one.memory.remember({ sessionId: "a", role: "user", text: "make the heron piece slower and keep the reeds olive green" });
  one.memory.remember({ sessionId: "a", role: "user", text: "a clock that chimes on the hour" });
  one.memory.note("They prefer lowercase titles.");
  two.memory.remember({ sessionId: "b", role: "user", text: "a pond at dusk with lily pads" });
  assert.deepEqual(await one.sync.sync(), { ok: true });
  assert.deepEqual(await two.sync.sync(), { ok: true });   // pages of 2: `more` is followed
  assert.deepEqual(await one.sync.sync(), { ok: true });
  assert.equal(server.stored().length, 4);
  assert.deepEqual(texts(one.memory), texts(two.memory));
  assert.equal(texts(two.memory).length, 4);
  for (const record of server.stored()) {
    assert.ok(record.blob.length <= BLOB_MAX);
    const plain = Buffer.from(record.blob, "base64").toString("latin1");
    for (const word of ["heron", "clock", "lowercase", "pond"]) assert.ok(!plain.includes(word));
  }
  for (const call of server.calls) if (call.body?.records) for (const record of call.body.records) assert.deepEqual(Object.keys(record).sort(), ["blob", "id"]);
  // Forgotten on one device, gone on the other and on the server.
  assert.equal(one.memory.forget("heron"), 1);
  await one.sync.sync(); await two.sync.sync();
  assert.equal(texts(two.memory).some((text) => text.includes("heron")), false);
  assert.equal(server.stored().length, 3);
  // A second round sends nothing new.
  const posts = server.calls.filter((call) => call.method === "POST").length;
  await one.sync.sync(); await two.sync.sync();
  assert.equal(server.calls.filter((call) => call.method === "POST").length, posts);
  // Reopened, the store has what arrived from the other device.
  const reopened = openPersonMemory({ home: one.memory.stats().path.split("/.local/")[0], owner: "auth0|amy" });
  assert.equal(texts(reopened).some((text) => text.includes("pond")), true);
  one.sync.stop(); two.sync.stop();
});

test("erasing everything on one device erases the cloud and the other device, and keeps what was never sent", async (t) => {
  const server = fakeServer();
  const one = device(home(t), server), two = device(home(t), server);
  two.memory.adoptKey(one.memory.keyPhrase());
  one.memory.remember({ sessionId: "a", role: "user", text: "make the heron piece slower" });
  await one.sync.sync(); await two.sync.sync();
  assert.equal(two.memory.stats().turns, 1);
  two.memory.remember({ sessionId: "b", role: "user", text: "a pond at dusk with lily pads" });   // not sent yet
  assert.equal(one.memory.clear(), 1);
  await one.sync.sync();
  assert.equal(server.stored().length, 0);
  assert.equal(server.keyCheck, null);
  await two.sync.sync();
  assert.deepEqual(texts(two.memory), ["a pond at dusk with lily pads"]);
  assert.equal(server.stored().length, 1);
  one.sync.stop(); two.sync.stop();
});

test("a device with a different key is refused, stays local, and joins once it has the phrase", async (t) => {
  const server = fakeServer();
  const one = device(home(t), server), other = device(home(t), server);
  one.memory.remember({ sessionId: "a", role: "user", text: "a clock that chimes on the hour" });
  await one.sync.sync();
  other.memory.remember({ sessionId: "b", role: "user", text: "a pond at dusk with lily pads" });
  const refused = await other.sync.sync();
  assert.equal(refused.mismatch, true);
  assert.equal(other.memory.cloudState().mismatch, true);
  assert.equal(server.stored().length, 1);
  assert.deepEqual(texts(other.memory), ["a pond at dusk with lily pads"]);
  assert.match(memoryStatus(other.memory, other.sync), new RegExp(MISMATCH.replace(/[<>]/g, ".")));
  // The phrase from the first device: local records are sealed again under it, then everything meets.
  const before = other.memory.ids()[0];
  const said = await memoryCommand(other.memory, `key ${one.memory.keyPhrase()}`, { sync: other.sync });
  assert.match(said, /this device now shares that memory · 1 item kept here sealed again/);
  assert.notEqual(other.memory.ids()[0], before);
  assert.equal(other.memory.fingerprint, one.memory.fingerprint);
  const reopened = openPersonMemory({ home: other.memory.stats().path.split("/.local/")[0], owner: "auth0|amy" });
  assert.deepEqual(texts(reopened), ["a pond at dusk with lily pads"]);
  assert.deepEqual(await other.sync.sync(), { ok: true });
  await one.sync.sync();
  assert.equal(texts(one.memory).length, 2);
  assert.deepEqual(texts(one.memory), texts(other.memory));
  assert.match(await memoryCommand(other.memory, "key not enough words", { sync: other.sync }), /not taken · a memory key is 34 words/);
  one.sync.stop(); other.sync.stop();
});

test("a full cloud copy is reported and nothing is lost here", async (t) => {
  const server = fakeServer({ cap: 2 });
  const one = device(home(t), server);
  for (const word of ["heron", "clock", "pond"]) one.memory.remember({ sessionId: "a", role: "user", text: `a ${word} that drifts at night` });
  const result = await one.sync.sync();
  assert.equal(result.full, true);
  assert.equal(one.memory.stats().turns, 3);
  assert.match(memoryStatus(one.memory, one.sync), /the cloud copy is full/);
  one.sync.stop();
});

test("nothing is fetched when memory or the cloud is off, signed out, or the network is down", async (t) => {
  const server = fakeServer();
  const one = device(home(t), server);
  one.memory.remember({ sessionId: "a", role: "user", text: "a clock that chimes on the hour" });
  one.memory.setCloud(false);
  assert.deepEqual(await one.sync.sync(), { ok: false, off: true });
  one.sync.start(); one.sync.poke(0);
  await new Promise((resolve) => setTimeout(resolve, 20));
  one.memory.setCloud(true); one.memory.setEnabled(false);
  assert.deepEqual(await one.sync.sync(), { ok: false, off: true });
  assert.equal(server.calls.length, 0);
  one.memory.setEnabled(true);
  // No token function at all: sessionMemory never builds a sync.
  let built = 0;
  const signedIn = { handle: "amy", read: () => ({ access_token: "token", user: { sub: "auth0|amy", handle: "amy" } }) };
  const plain = sessionMemory({ session: signedIn, env: {}, home: home(t), sessionId: "s", sync: () => { built++; return { start() {}, stop() {} }; } });
  plain.remember("user", "a pond at dusk");
  assert.equal(built, 0); assert.equal(plain.sync(), null);
  for (const options of [{ session: { read: () => null } }, { session: signedIn, private: true }, { session: signedIn, env: { AESEL_BENCH_BACKEND: "ac" } },
    { session: signedIn, env: { AESEL_MEMORY: "off" } }, { session: signedIn, env: { AESEL_MEMORY_CLOUD: "off" } }]) {
    const memories = sessionMemory({ env: {}, home: home(t), sessionId: "s", token: async () => "token", sync: () => { built++; return { start() {}, stop() {} }; }, ...options });
    memories.remember("user", "a pond at dusk"); memories.recall("pond");
  }
  assert.equal(built, 0);
  const wired = sessionMemory({ session: signedIn, env: {}, home: home(t), sessionId: "s", token: async () => "token", sync: () => { built++; return { start() {}, stop() {} }; } });
  wired.remember("user", "a pond at dusk");
  assert.equal(built, 1);
  // Offline: silent, and the record is still owed.
  const down = createMemorySync({ memory: one.memory, token: async () => "token", site: "https://example.test", fetch: async () => { throw new Error("offline"); } });
  const result = await down.sync();
  assert.equal(result.ok, false); assert.equal(result.error, "offline");
  assert.equal(down.status().pending, 1);
  await one.sync.sync();
  assert.equal(server.stored().length, 1);
  one.sync.stop(); down.stop();
});

test("a turn is sent shortly after it is kept, and the key notice shows the phrase in rows", async (t) => {
  const server = fakeServer();
  const one = device(home(t), server);
  one.memory.remember({ sessionId: "a", role: "user", text: "a clock that chimes on the hour 🕰️".repeat(40) });
  assert.equal(server.calls.length, 0);          // nothing on the call that kept it
  await new Promise((resolve) => setTimeout(resolve, 60));
  assert.equal(server.stored().length, 1);
  const notice = keyNotice(one.memory).split("\n");
  assert.equal(notice[0], `Memory key · ${one.memory.fingerprint}`);
  assert.equal(notice.slice(1, 7).join(" ").trim().split(/\s+/).length, 34);
  assert.deepEqual(phraseToKey(notice.slice(1, 7).join(" ")), phraseToKey(one.memory.keyPhrase()));
  const status = memoryStatus(one.memory, one.sync);
  assert.match(status, /cloud · on · synced \d{4}-\d\d-\d\d \d\d:\d\d/);
  assert.match(status, /lose every device and the key phrase and the memory is gone/);
  assert.match(await memoryCommand(one.memory, "cloud off", { sync: one.sync }), /cloud off/);
  assert.match(memoryStatus(one.memory, one.sync), /cloud · off · kept on this machine only/);
  // Nothing in the store's folder or the key folder names a word that was said.
  const root = one.memory.stats().path;
  for (const name of readdirSync(root)) assert.ok(!readFileSync(join(root, name)).toString("latin1").includes("chimes"), name);
  one.sync.stop();
});
