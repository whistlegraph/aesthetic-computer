// sack.test, 2026.11.18
// The sack API against an in-memory database and storage: nothing is uploaded.
//   node --test tests/sack.test.mjs

import test from "node:test";
import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { mkdtempSync, writeFileSync, openSync, writeSync, closeSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { createHandler } from "../system/netlify/functions/sack.mjs";
import {
  cleanName, uniqueName, cleanType, parseDrop, partCount, storageFor, zipStream,
  PART_BYTES, HANDLE_LIMIT, FILE_LIMIT, GB,
} from "../system/backend/sack.mjs";

// ── Fakes ───────────────────────────────────────────────────────────────────
const matches = (doc, query) => Object.entries(query).every(([key, want]) => {
  if (key.startsWith("files.")) return doc.files.some(file => matches(file, { [key.slice(6)]: want }));
  if (want && typeof want === "object") {
    if ("$ne" in want) return doc[key] !== want.$ne;
    if ("$in" in want) return want.$in.includes(doc[key]);
    if ("$exists" in want) return Object.hasOwn(doc, key) === want.$exists;
  }
  return doc[key] === want;
});

function fakeCollection() {
  const docs = [];
  const collection = {
    docs,
    createIndex: async () => {},
    findOne: async (query) => docs.find((doc) => matches(doc, query)) || null,
    find: (query) => {
      let found = docs.filter((doc) => matches(doc, query));
      const cursor = { sort: () => cursor, limit: () => cursor, toArray: async () => found };
      return cursor;
    },
    insertOne: async (doc) => { docs.push({ _id: docs.length + 1, ...structuredClone(doc) }); },
    updateOne: async (query, change) => {
      const doc = docs.find((each) => matches(each, query));
      if (!doc) return { matchedCount: 0 };
      for (const [key, value] of Object.entries(change.$set || {})) {
        if (key === "files.$") doc.files[doc.files.findIndex(f => f.uploadId === query["files.uploadId"])] = structuredClone(value);
        else doc[key] = structuredClone(value);
      }
      for (const [key, value] of Object.entries(change.$pull || {})) doc[key] = doc[key].filter(item => !matches(item, value));
      for (const [key, value] of Object.entries(change.$push || {})) doc[key].push(...structuredClone(value.$each));
      for (const key of Object.keys(change.$unset || {})) delete doc[key];
      return { matchedCount: 1 };
    },
    findOneAndUpdate: async (query, change) => {
      const found = docs.find(doc => matches(doc, query));
      if (!found) return null;
      await collection.updateOne(query, change);
      return structuredClone(found);
    },
  };
  return collection;
}

function fakeDb() {
  const collections = new Map();
  const collection = (name) => {
    if (!collections.has(name)) collections.set(name, fakeCollection());
    return collections.get(name);
  };
  return { collection, docs: collection("sacks").docs };
}

// Storage that remembers what was begun and lets a test say what "arrived".
function fakeStore() {
  const store = {
    begun: new Map(), objects: new Map(), aborted: [], removed: [],
    begin: async (key) => { store.begun.set(key, "up-" + store.begun.size); return store.begun.get(key); },
    partUrl: async (key, uploadId, n) => `https://storage.test/${key}?uploadId=${uploadId}&partNumber=${n}`,
    complete: async (key) => {
      if (!store.objects.has(key)) throw new Error("nothing uploaded");
      return store.objects.get(key).length;
    },
    abort: async (key) => { store.aborted.push(key); },
    remove: async (keys) => { store.removed.push(...keys); for (const key of keys) store.objects.delete(key); },
    readUrl: async (key, name, inline) => `https://storage.test/${key}?as=${inline ? "inline" : "attachment"}&name=${encodeURIComponent(name)}`,
    read: async (key) => (async function* () { yield store.objects.get(key); })(),
    open: async (key, range) => {
      const all = store.objects.get(key);
      const [, a, b] = /bytes=(\d*)-(\d*)/.exec(range || "") || [];
      const first = range ? Number(a || 0) : 0, last = range && b ? Number(b) : all.length - 1;
      const part = all.subarray(first, last + 1);
      return { body: new Blob([part]).stream(), length: part.length,
        range: range ? `bytes ${first}-${last}/${all.length}` : undefined };
    },
  };
  return store;
}

function rig({ handle = "elias" } = {}) {
  const db = fakeDb(), store = fakeStore();
  let n = 0;
  const handler = createHandler({
    connectDatabase: async () => ({ db, disconnect: async () => {} }),
    openStorage: () => store,
    authorize: async (headers) => headers.authorization ? { sub: headers.authorization.replace("Bearer ", "") } : undefined,
    handleFor: async (sub) => sub === "auth0|nohandle" ? null : handle,
    newCode: async () => "sk" + ++n,
  });
  const call = async (method, { as, query, body, headers = {} } = {}) => {
    const res = await handler({ httpMethod: method, headers: { ...headers, ...(as ? { authorization: "Bearer " + as } : {}) },
      queryStringParameters: query || {}, body: body ? JSON.stringify(body) : null });
    return { status: res.statusCode, headers: res.headers, raw: res.body,
      json: typeof res.body === "string" && res.body ? JSON.parse(res.body) : null };
  };
  return { db, store, call };
}

const ME = "auth0|me", OTHER = "auth0|other";

// ── Names and limits ────────────────────────────────────────────────────────
test("names lose folders and control characters but keep their letters", () => {
  assert.equal(cleanName("../../etc/passwd"), "passwd");
  assert.equal(cleanName("C:\\music\\GG4m4l4n.wav"), "GG4m4l4n.wav");
  assert.equal(cleanName("lær\u0000 klokken.mp3"), "lær klokken.mp3");
  assert.equal(cleanName(".."), "file");
  assert.equal(cleanName(""), "file");
});

test("a repeated name is numbered", () => {
  assert.equal(uniqueName("a.wav", new Set(["a.wav"])), "a (2).wav");
  assert.equal(uniqueName("a.wav", new Set(["a.wav", "a (2).wav"])), "a (3).wav");
  assert.equal(uniqueName("notes", new Set(["notes"])), "notes (2)");
});

test("types are kept only when they look like types", () => {
  assert.equal(cleanType("audio/wav"), "audio/wav");
  assert.equal(cleanType("text/html; charset=utf-8"), "application/octet-stream");
  assert.equal(cleanType(""), "application/octet-stream");
});

test("a drop is refused when empty, zero-sized or over 2 GB", () => {
  assert.throws(() => parseDrop([]), /at least one/);
  assert.throws(() => parseDrop([{ name: "a", bytes: 0 }]), /above zero/);
  assert.throws(() => parseDrop([{ name: "big.mov", bytes: FILE_LIMIT + 1 }]), /2 GB/);
  assert.equal(parseDrop([{ name: "a.wav", bytes: 5 }, { name: "a.wav", bytes: 6 }])[1].name, "a (2).wav");
});

test("parts cover the file", () => {
  assert.equal(partCount(1), 1);
  assert.equal(partCount(PART_BYTES), 1);
  assert.equal(partCount(PART_BYTES + 1), 2);
  assert.equal(partCount(123694700), 8); // GG4m4l4n.wav
});

// ── The API ─────────────────────────────────────────────────────────────────
test("a drop becomes a sack anyone can open, download from and zip", async () => {
  const { store, call, db } = rig();
  const begun = await call("POST", { as: ME, body: { action: "begin",
    files: [{ name: "GG4m4l4n.wav", bytes: 123694700, type: "audio/wav" }, { name: "note.html", bytes: 12, type: "text/html" }] } });
  assert.equal(begun.status, 200);
  assert.equal(begun.json.code, "sk1");
  assert.equal(begun.json.uploads[0].parts.length, 8);
  assert.equal(begun.json.uploads[1].parts.length, 1);

  // Nothing shows until it is committed.
  assert.deepEqual((await call("GET", { query: { code: "sk1" } })).json.sack.files, []);

  const [wav, note] = db.docs[0].files;
  store.objects.set(wav.key, Buffer.from("RIFFfake"));
  store.objects.set(note.key, Buffer.from("<b>hi</b>"));
  const done = await call("POST", { as: ME, body: { action: "commit", code: "sk1", ids: [wav.id, note.id] } });
  assert.deepEqual(done.json.failed, []);

  const { sack } = (await call("GET", { query: { code: "sk1" } })).json; // no login
  assert.equal(sack.handle, "@elias");
  assert.equal(sack.name, "GG4m4l4n.wav");
  assert.equal(sack.bytes, 8 + 9); // what arrived, not what was declared
  assert.ok(sack.files[0].inline, "audio plays in the page");
  assert.equal(sack.files[1].inline, undefined, "html never runs from storage");
  assert.equal(JSON.stringify(sack).includes(ME), false, "no account id leaves");

  // Files live at short addresses on this origin, never a storage URL.
  assert.equal(sack.files[0].inline, `/media/sack/sk1/${wav.id}/GG4m4l4n.wav`);
  assert.equal(sack.files[1].download, `/media/sack/sk1/${note.id}/note.html?download=1`);
  const file = await call("GET", { query: { code: "sk1", file: note.id, inline: "1" } });
  assert.equal(file.status, 302, "old ?file= links move to the /media address");
  assert.equal(file.headers.Location, `/media/sack/sk1/${note.id}/note.html?download=1`);

  const page = await call("GET", { query: { code: "sk1", file: note.id, stream: "1" } });
  assert.equal(page.status, 200);
  assert.equal(page.headers["Content-Type"], "application/octet-stream", "html never renders here");
  assert.match(page.headers["Content-Disposition"], /^attachment/);
  assert.equal(await new Response(page.raw).text(), "<b>hi</b>");

  const sound = await call("GET", { query: { code: "sk1", file: wav.id, stream: "1" }, headers: { range: "bytes=4-7" } });
  assert.equal(sound.status, 206, "audio and video can seek");
  assert.equal(sound.headers["Content-Type"], "audio/wav");
  assert.equal(sound.headers["Content-Range"], "bytes 4-7/8");
  assert.match(sound.headers["Content-Disposition"], /^inline/);
  assert.equal(await new Response(sound.raw).text(), "fake");

  const zip = await call("GET", { query: { code: "sk1", zip: "1" } });
  assert.equal(zip.headers["Content-Type"], "application/zip");
  const chunks = [];
  for await (const chunk of zip.raw) chunks.push(chunk);
  const path = join(mkdtempSync(join(tmpdir(), "sack-")), "out.zip");
  writeFileSync(path, Buffer.concat(chunks));
  assert.match(execFileSync("unzip", ["-t", path]).toString(), /No errors detected/);
  assert.equal(execFileSync("unzip", ["-p", path, "note.html"]).toString(), "<b>hi</b>");
});

test("an upload that never arrived is dropped, not kept", async () => {
  const { call, db, store } = rig();
  await call("POST", { as: ME, body: { action: "begin", files: [{ name: "a.wav", bytes: 10 }] } });
  const [file] = db.docs[0].files;
  const done = await call("POST", { as: ME, body: { action: "commit", code: "sk1", ids: [file.id] } });
  assert.deepEqual(done.json.failed, [file.id]);
  assert.deepEqual(db.docs[0].files, []);
  assert.deepEqual(store.aborted, [file.key]);
});

test("a sack belongs to its handle: others cannot add, rename or delete", async () => {
  const { call } = rig();
  await call("POST", { as: ME, body: { action: "begin", files: [{ name: "a.wav", bytes: 10 }] } });
  assert.equal((await call("POST", { as: OTHER, body: { action: "begin", code: "sk1", files: [{ name: "b", bytes: 1 }] } })).status, 404);
  assert.equal((await call("POST", { as: OTHER, body: { action: "rename", code: "sk1", name: "mine" } })).status, 404);
  assert.equal((await call("DELETE", { as: OTHER, query: { code: "sk1" } })).status, 404);
  assert.equal((await call("DELETE", { query: { code: "sk1" } })).status, 401);
  assert.equal((await call("POST", { as: "auth0|nohandle", body: { action: "begin", files: [{ name: "a", bytes: 1 }] } })).status, 403);
});

test("space is counted per handle and a full handle is refused", async () => {
  const { call, db } = rig();
  const half = { name: "half.mov", bytes: FILE_LIMIT };
  for (let i = 0; i < 5; i++)
    assert.equal((await call("POST", { as: ME, body: { action: "begin", files: [half] } })).status, 200);
  const mine = await call("GET", { as: ME });
  assert.equal(mine.json.used, 10 * GB);
  assert.equal(mine.json.limit, HANDLE_LIMIT);
  const over = await call("POST", { as: ME, body: { action: "begin", files: [{ name: "one-more", bytes: 1 }] } });
  assert.equal(over.status, 413);
  assert.equal((await call("POST", { as: OTHER, body: { action: "begin", files: [half] } })).status, 200);

  // A day-old unfinished upload stops holding space.
  for (const doc of db.docs) for (const file of doc.files) file.at = new Date(Date.now() - 25 * 3600 * 1000);
  assert.equal((await storageFor(db, ME)).bytes, 0);
});

test("room participants and account grants get their effective upload limits", async () => {
  const { call, db, store } = rig();
  const mine = async () => (await call("GET", { as: ME })).json;
  const begin = async (bytes) => call("POST", { as: ME, body: {
    action: "begin", fileLimit: 50 * GB, files: [{ name: "masters.zip", bytes }],
  } });
  assert.equal((await mine()).fileLimit, 2 * GB);
  assert.equal((await begin(2 * GB + 1)).status, 400);
  for (const [collection, record] of [
    ["chat-clock", { user: ME }], ["laklok-themes", { _id: ME }],
    ["account-activity", { user: ME, tenant: "aesthetic", piece: "laklok", action: "piece_opened" }],
  ]) {
    db.collection(collection).docs.push(record);
    assert.equal((await mine()).fileLimit, 10 * GB);
    assert.equal((await mine()).limit, HANDLE_LIMIT);
    db.collection(collection).docs.pop();
  }
  db.collection("@handles").docs.push({ _id: ME, sackLimits: { fileLimit: 10 * GB, limit: 50 * GB } });
  assert.equal((await mine()).limit, 50 * GB);
  assert.equal((await call("GET", { as: OTHER })).json.fileLimit, FILE_LIMIT);
  assert.equal((await begin(10 * GB + 1)).status, 400);
  assert.equal((await begin(10 * GB)).status, 200);
  const [file] = db.docs[0].files;
  store.objects.set(file.key, { length: 10 * GB });
  const commit = async (doc) => call("POST", { as: ME, body: {
    action: "commit", code: doc.code, ids: [doc.files[0].id],
  } });
  assert.deepEqual((await commit(db.docs[0])).json.failed, []);
  assert.equal((await begin(10 * GB)).status, 200);
  const [oversize] = db.docs[1].files;
  store.objects.set(oversize.key, { length: 10 * GB + 1 });
  assert.deepEqual((await commit(db.docs[1])).json.failed, [oversize.id]);
  assert.equal((await mine()).used, 10 * GB);
});

test("concurrent drops respect available storage", async () => {
  const { call, db } = rig();
  db.collection("laklok-themes").docs.push({ _id: ME });
  const begin = () => call("POST", { as: ME, body: { action: "begin", files: [{ name: "large", bytes: 6 * GB }] } });
  const results = await Promise.all([begin(), begin()]);
  assert.ok(results.some(r => r.status === 413));
  assert.ok((await storageFor(db, ME)).bytes <= HANDLE_LIMIT);
});

test("file removal is permanent, while older clients deleting a whole sack move it to Trash", async () => {
  const { call, db, store } = rig();
  await call("POST", { as: ME, body: { action: "begin", files: [{ name: "a", bytes: 3 }, { name: "b", bytes: 3 }] } });
  const [a, b] = db.docs[0].files;
  store.objects.set(a.key, Buffer.from("aaa")); store.objects.set(b.key, Buffer.from("bbb"));
  await call("POST", { as: ME, body: { action: "commit", code: "sk1", ids: [a.id, b.id] } });
  const less = await call("DELETE", { as: ME, query: { code: "sk1", file: a.id } });
  assert.deepEqual(less.json.sack.files.map((file) => file.name), ["b"]);
  assert.deepEqual(store.removed, [a.key]);
  assert.equal((await call("DELETE", { as: ME, query: { code: "sk1" } })).json.deleted, true);
  assert.equal((await call("GET", { query: { code: "sk1" } })).status, 404);
  assert.deepEqual(store.removed, [a.key]);
  assert.equal((await call("GET", { as: ME })).json.used, 3);
  assert.deepEqual((await storageFor(db, ME)), { bytes: 0, sacks: 0, files: 0 });
});

async function recordedSack() {
  const { call, db, store } = rig();
  const code = "sk1";
  const post = (action, extra = {}, as = ME) => call("POST", { as, body: { action, code, ...extra } });
  const bin = async (as = ME) => (await call("GET", { as, query: { trash: "1" } })).json.sacks;
  await post("begin", { code: undefined, name: "Studio masters",
    files: [{ name: "a.wav", type: "audio/wav", bytes: 3 }, { name: "b", bytes: 3 }] });
  const files = db.docs[0].files.slice();
  for (const f of files) store.objects.set(f.key, Buffer.from("abc"));
  await post("commit", { ids: files.map(f => f.id) });
  return { call, db, store, post, bin, code, files };
}

test("only the owner can trash a sack, see it in Trash, restore it or delete it forever", async () => {
  const { call, db, store, post, bin, code, files: [file] } = await recordedSack();
  assert.equal((await call("GET", { query: { trash: "1" } })).status, 401);
  assert.equal((await post("trash", {}, OTHER)).status, 404);
  assert.equal((await post("trash", { code: { $ne: "" } })).status, 400);
  assert.equal((await call("DELETE", { as: ME, query: { code, file: "" } })).status, 404);
  assert.equal((await call("GET", { as: ME, query: { only: code } })).json.sacks[0].code, code);
  assert.deepEqual((await call("GET", { as: OTHER, query: { only: code } })).json.sacks, []);
  assert.equal((await post("trash")).json.trashed, true);
  assert.equal((await post("trash")).status, 404);
  assert.deepEqual((await call("GET", { as: ME })).json.sacks, []);
  assert.deepEqual(await bin(OTHER), []);
  const [entry] = await bin();
  assert.equal(entry.code, code);
  assert.equal(entry.files, 2);
  assert.equal(entry.bytes, 6);
  assert.ok(entry.trashId);
  assert.ok(!JSON.stringify(entry).includes(ME) && !JSON.stringify(entry).includes(file.key));
  const target = { trashId: entry.trashId };
  for (const action of ["restore", "purge"]) {
    assert.equal((await post(action, target, OTHER)).status, 404);
    assert.equal((await post(action, target, null)).status, 401);
    assert.equal((await post(action)).status, 400);
    assert.equal((await post(action, { trashId: { $exists: true } })).status, 400);
  }
  for (const extra of [{}, { zip: "1" }, { file: file.id }, { file: file.id, stream: "1" }, { file: file.id, waveform: "1" }])
    assert.equal((await call("GET", { query: { code, ...extra } })).status, 404);
  for (const action of ["rename", "begin", "commit"])
    assert.equal((await post(action)).status, 404);
  assert.equal((await call("DELETE", { as: ME, query: { code, file: file.id } })).status, 404);
  assert.deepEqual(await storageFor(db, ME), { bytes: 0, sacks: 0, files: 0 });
  assert.equal((await call("GET", { as: ME })).json.used, 6);
  assert.equal(store.objects.size, 2);
  assert.equal((await post("restore", target)).json.restored, true);
  assert.deepEqual(await bin(), []);
  const restored = (await call("GET", { query: { code } })).json.sack;
  assert.equal(restored.name, "Studio masters");
  assert.equal(restored.files.length, 2);
  assert.ok(!("trashId" in restored));
  const stream = await call("GET", { query: { code, file: file.id, stream: "1" } });
  assert.match(stream.headers["Cache-Control"], /no-store/);
  assert.equal(await new Response(stream.raw).text(), "abc");
  assert.equal((await post("purge", target)).status, 404, "cannot purge an active sack");
  await post("trash");
  assert.equal((await post("purge", target)).status, 404, "a stale tab cannot purge a later deletion");
  const next = { trashId: (await bin())[0].trashId };
  assert.equal((await post("purge", next)).json.purged, true);
  assert.equal(store.objects.size, 0);
  assert.equal((await call("GET", { as: ME })).json.used, 0);
  assert.deepEqual(await bin(), []);
  assert.equal((await post("restore", next)).status, 404);
  assert.equal(db.docs[0].code, code, "the old link cannot be reused for other files");
});

test("Trash retains quota and a failed purge stays private and retryable", async () => {
  const { call, post, store, bin, code } = await recordedSack();
  await post("begin", { files: [{ name: "pending", bytes: 1 }] });
  await post("trash");
  const target = { trashId: (await bin())[0].trashId };
  const fill = () => post("begin", { code: undefined,
    files: Array.from({ length: 5 }, () => ({ name: "big", bytes: FILE_LIMIT })) });
  assert.equal((await fill()).status, 413);
  const remove = store.remove;
  store.remove = async keys => {
    assert.equal((await post("restore", target)).status, 404, "purge wins the race before deleting any bytes");
    await remove(keys.slice(0, 1));
    throw new Error("storage interrupted");
  };
  assert.equal((await post("purge", target)).status, 503);
  assert.equal((await bin())[0].purging, true);
  assert.equal((await post("restore", target)).status, 404);
  assert.equal((await call("GET", { query: { code } })).status, 404);
  assert.equal((await fill()).status, 413);
  store.remove = remove;
  assert.equal((await post("purge", target)).status, 200);
  assert.ok(store.aborted.length);
  assert.equal(store.objects.size, 0);
  assert.equal((await fill()).status, 200);
});

test("permanent deletion cleans up an upload that finishes while the sack is being purged", async () => {
  const { call, post, store, bin, code, db } = await recordedSack();
  await post("begin", { files: [{ name: "pending", bytes: 2 }] });
  const pending = db.docs[0].files.at(-1);
  const started = Promise.withResolvers(), finish = Promise.withResolvers();
  store.complete = async key => {
    started.resolve();
    await finish.promise;
    store.objects.set(key, Buffer.from("ok"));
    return 2;
  };
  const commit = post("commit", { ids: [pending.id] });
  await started.promise;
  await post("trash");
  const remove = store.remove;
  store.remove = async keys => {
    await remove(keys);
    store.remove = remove;
    finish.resolve();
    assert.equal((await commit).status, 404);
  };
  assert.equal((await post("purge", { trashId: (await bin())[0].trashId })).status, 200);
  assert.equal(store.objects.size, 0);
  assert.equal((await call("GET", { query: { code } })).status, 404);
});

test("a zip past 4 GB keeps valid offsets", async () => {
  // Sparse entries: 3 files of 1.5 GB of zeros, never held in memory at once.
  const block = Buffer.alloc(8 * 1024 * 1024);
  const big = (name) => ({ name, open: async function* () { for (let i = 0; i < 192; i++) yield block; } });
  let total = 0, tail = Buffer.alloc(0);
  for await (const chunk of zipStream([big("a.bin"), big("b.bin"), big("c.bin"), { name: "end.txt", open: async function* () { yield Buffer.from("end"); } }])) {
    total += chunk.length;
    tail = Buffer.concat([tail, chunk]).subarray(-400);
  }
  assert.ok(total > 2 ** 32);
  assert.ok(tail.includes(Buffer.from([0x50, 0x4b, 0x06, 0x06])), "zip64 end record");
  assert.ok(tail.includes(Buffer.from([0x50, 0x4b, 0x06, 0x07])), "zip64 locator");
  assert.equal(tail.readUInt32LE(tail.length - 22), 0x06054b50);
});

test("a 10 GB single master is readable as one ZIP64 archive entry", async () => {
  const dir = mkdtempSync(join(tmpdir(), "sack-zip64-"));
  const path = join(dir, "masters.zip");
  const block = Buffer.alloc(8 * 1024 * 1024);
  const bytes = 10 * GB;
  const last = block.subarray(0, bytes % block.length);
  const entry = { name: "master.wav", bytes, open: async function* () {
    for (let i = 0; i < Math.floor(bytes / block.length); i++) yield block;
    if (last.length) yield last;
  } };
  try {
    const fd = openSync(path, "w");
    let offset = 0;
    try {
      for await (const chunk of zipStream([entry])) {
        // Seek over the zero payload. Only the archive headers occupy disk.
        if (chunk !== block && chunk !== last) writeSync(fd, chunk, 0, chunk.length, offset);
        offset += chunk.length;
      }
    } finally { closeSync(fd); }
    const inspect = execFileSync("unzip", ["-l", path]).toString();
    assert.match(inspect, /10000000000\s+.*master\.wav/);
    // Check the local header and payload with an independent ZIP reader too.
    execFileSync("python3", ["-c", [
      "import sys, zipfile",
      "with zipfile.ZipFile(sys.argv[1]) as archive:",
      "    with archive.open('master.wav') as master:",
      "        assert master.read(16) == bytes(16)",
    ].join("\n"), path]);
  } finally { rmSync(dir, { recursive: true, force: true }); }
});

test("WAV previews sample the timeline with bounded range reads", async () => {
  const { sampleWaveform } = await import("../system/backend/sack-waveform.mjs");
  const frames = 800_000, wav = Buffer.alloc(44 + frames * 2);
  wav.write("RIFF"); wav.writeUInt32LE(wav.length - 8, 4); wav.write("WAVEfmt ", 8);
  wav.writeUInt32LE(16, 16); wav.writeUInt16LE(1, 20); wav.writeUInt16LE(1, 22);
  wav.writeUInt16LE(2, 32); wav.writeUInt16LE(16, 34);
  wav.write("data", 36); wav.writeUInt32LE(frames * 2, 40);
  for (let i = frames / 2; i < frames; i++) wav.writeInt16LE(-32768, 44 + i * 2);
  let bytes = 0;
  const peaks = await sampleWaveform(wav.length, (first, last) => {
    bytes += last - first + 1;
    return wav.subarray(first, last + 1);
  });
  assert.deepEqual(peaks, [...Array(32).fill(0), ...Array(32).fill(255)]);
  assert.ok(bytes <= 131072);
  assert.deepEqual(await sampleWaveform(64, () => Buffer.alloc(64)), []);
});
