import test from "node:test";
import assert from "node:assert/strict";
import { createHandler, RECORDS, STATE, CAP } from "../netlify/functions/aesel-memory.mjs";

// A small in-memory stand-in for the two Mongo collections the handler uses.
const get = (doc, path) => path.split(".").reduce((value, key) => value?.[key], doc);
const cmp = (a, b) => (a instanceof Date ? a.getTime() : a) - (b instanceof Date ? b.getTime() : b);
function matches(doc, filter) {
  return Object.entries(filter).every(([key, want]) => {
    const have = get(doc, key);
    if (want && typeof want === "object" && !(want instanceof Date) && Object.keys(want).some((k) => k.startsWith("$"))) {
      return Object.entries(want).every(([op, value]) => ({
        $gt: () => have !== undefined && cmp(have, value) > 0, $lt: () => have !== undefined && cmp(have, value) < 0,
        $ne: () => have !== value, $in: () => value.includes(have), $exists: () => (have !== undefined) === value,
      })[op]());
    }
    return have === want;
  });
}
function apply(doc, update, inserting) {
  for (const [key, value] of Object.entries(update.$set || {})) doc[key] = value;
  for (const [key, value] of Object.entries(update.$inc || {})) doc[key] = (doc[key] || 0) + value;
  for (const key of Object.keys(update.$unset || {})) delete doc[key];
  if (inserting) for (const [key, value] of Object.entries(update.$setOnInsert || {})) if (!(key in doc) || !(update.$inc && key in update.$inc)) doc[key] ??= value;
}
function collection(unique) {
  const docs = [];
  const clash = (doc) => unique && docs.some((d) => unique.every((k) => d[k] === doc[k]));
  const upsert = (filter, update) => {
    const doc = {};
    for (const [key, value] of Object.entries(filter)) if (!value || typeof value !== "object") doc[key] = value;
    apply(doc, update, true); docs.push(doc); return doc;
  };
  return {
    docs,
    async createIndex() {},
    async findOne(filter) { return docs.find((d) => matches(d, filter)) ?? null; },
    find(filter) {
      let rows = docs.filter((d) => matches(d, filter));
      const cursor = {
        sort(spec) { const [[key, dir]] = Object.entries(spec); rows = [...rows].sort((a, b) => dir * cmp(a[key], b[key])); return cursor; },
        limit(n) { rows = rows.slice(0, n); return cursor; },
        async toArray() { return rows.map((d) => ({ ...d })); },
      };
      return cursor;
    },
    async countDocuments(filter) { return docs.filter((d) => matches(d, filter)).length; },
    async insertMany(rows) {
      let insertedCount = 0, failed = false;
      for (const row of rows) { if (clash(row)) failed = true; else { docs.push({ ...row }); insertedCount++; } }
      if (failed) throw Object.assign(new Error("duplicate"), { code: 11000, result: { insertedCount } });
      return { insertedCount };
    },
    async updateOne(filter, update, options = {}) {
      const doc = docs.find((d) => matches(d, filter));
      if (doc) { apply(doc, update, false); return { matchedCount: 1, modifiedCount: 1 }; }
      if (options.upsert) { upsert(filter, update); return { matchedCount: 0, modifiedCount: 0, upsertedCount: 1 }; }
      return { matchedCount: 0, modifiedCount: 0 };
    },
    async findOneAndUpdate(filter, update, options = {}) {
      let doc = docs.find((d) => matches(d, filter));
      if (doc) apply(doc, update, false); else if (options.upsert) doc = upsert(filter, update);
      return doc ? { ...doc } : null;
    },
    async deleteMany(filter) {
      let deletedCount = 0;
      for (let i = docs.length - 1; i >= 0; i--) if (matches(docs[i], filter)) { docs.splice(i, 1); deletedCount++; }
      return { deletedCount };
    },
  };
}

function setup() {
  const store = { [RECORDS]: collection(["user", "id"]), [STATE]: collection(["_id"]) };
  const db = { collection: (name) => store[name] };
  let clock = Date.parse("2026-12-11T12:00:00Z");
  const handle = createHandler({
    authorize: async ({ authorization }) => (authorization?.startsWith("Bearer ") && authorization.length > 7 ? { sub: authorization.slice(7) } : null),
    connect: async () => ({ db }),
    now: () => new Date(clock),
  });
  const call = async (method, { user = "ann", body, query } = {}) => {
    const result = await handle({ httpMethod: method, headers: user ? { authorization: `Bearer ${user}` } : {},
      queryStringParameters: query, body: body === undefined ? undefined : JSON.stringify(body) });
    return { status: result.statusCode, ...(result.body ? JSON.parse(result.body) : {}) };
  };
  return { call, store, wait: (ms) => { clock += ms; } };
}
const id = (n, kind = "t") => kind + n.toString(16).padStart(14, "0");
const blob = (text) => Buffer.from(text).toString("base64");
const KEY = "a1b2c3d4e5f60718", OTHER = "ffffffff00000000";

test("every method needs a valid sign-in", async () => {
  const { call } = setup();
  for (const method of ["GET", "POST", "DELETE"]) assert.equal((await call(method, { user: null, body: {} })).status, 401);
  assert.equal((await setup().call("GET", { user: "" })).status, 401);
  assert.equal((await call("PUT", { body: {} })).status, 405);
});

test("records go up and come back in order, with the key check", async () => {
  const { call, wait } = setup();
  const up = await call("POST", { body: { keyCheck: KEY, records: [{ id: id(1), blob: blob("one") }, { id: id(2, "n"), blob: blob("two") }] } });
  assert.deepEqual({ status: up.status, accepted: up.accepted, cursor: up.cursor, keyCheck: up.keyCheck }, { status: 200, accepted: 2, cursor: 2, keyCheck: KEY });
  wait(6000);
  const down = await call("GET");
  assert.equal(down.status, 200);
  assert.deepEqual(down.records, [{ id: id(1), seq: 1, blob: blob("one") }, { id: id(2, "n"), seq: 2, blob: blob("two") }]);
  assert.deepEqual({ cursor: down.cursor, more: down.more, keyCheck: down.keyCheck, count: down.count }, { cursor: 2, more: false, keyCheck: KEY, count: 2 });
  const empty = await call("GET", { query: { since: "2" } });
  assert.deepEqual({ records: empty.records, cursor: empty.cursor, more: empty.more }, { records: [], cursor: 2, more: false });
});

test("since and limit page through the records", async () => {
  const { call, wait } = setup();
  await call("POST", { body: { keyCheck: KEY, records: [1, 2, 3, 4, 5].map((n) => ({ id: id(n), blob: blob("r" + n) })) } });
  wait(6000);
  const first = await call("GET", { query: { limit: "2" } });
  assert.deepEqual([first.records.map((r) => r.seq), first.cursor, first.more], [[1, 2], 2, true]);
  const second = await call("GET", { query: { since: String(first.cursor), limit: "2" } });
  assert.deepEqual([second.records.map((r) => r.seq), second.cursor, second.more], [[3, 4], 4, true]);
  const third = await call("GET", { query: { since: String(second.cursor), limit: "2" } });
  assert.deepEqual([third.records.map((r) => r.seq), third.cursor, third.more], [[5], 5, false]);
});

test("a reader's cursor stops short of records still settling", async () => {
  const { call, wait } = setup();
  await call("POST", { body: { keyCheck: KEY, records: [{ id: id(1), blob: blob("old") }] } });
  wait(6000);
  await call("POST", { body: { keyCheck: KEY, records: [{ id: id(2), blob: blob("new") }] } });
  const young = await call("GET");
  assert.deepEqual([young.records.length, young.cursor, young.more], [2, 1, false]);
  wait(6000);
  assert.equal((await call("GET", { query: { since: "1" } })).cursor, 2);
});

test("an id that is already stored is ignored", async () => {
  const { call, wait } = setup();
  await call("POST", { body: { keyCheck: KEY, records: [{ id: id(1), blob: blob("first") }] } });
  const again = await call("POST", { body: { keyCheck: KEY, records: [{ id: id(1), blob: blob("changed") }, { id: id(2), blob: blob("new") }] } });
  assert.deepEqual([again.status, again.accepted, again.cursor], [200, 1, 2]);
  const none = await call("POST", { body: { keyCheck: KEY, records: [{ id: id(1), blob: blob("x") }] } });
  assert.deepEqual([none.status, none.accepted, none.cursor], [200, 0, 2]);
  wait(6000);
  assert.equal((await call("GET")).records[0].blob, blob("first"));
});

test("a different key is refused and writes nothing", async () => {
  const { call } = setup();
  await call("POST", { body: { keyCheck: KEY, records: [{ id: id(1), blob: blob("mine") }] } });
  const wrong = await call("POST", { body: { keyCheck: OTHER, records: [{ id: id(2), blob: blob("theirs") }] } });
  assert.deepEqual([wrong.status, wrong.error], [409, "key-mismatch"]);
  const after = await call("GET");
  assert.deepEqual([after.count, after.keyCheck], [1, KEY]);
});

test("deleting ids leaves tombstones other devices can read", async () => {
  const { call, store, wait } = setup();
  await call("POST", { body: { keyCheck: KEY, records: [1, 2, 3].map((n) => ({ id: id(n), blob: blob("r" + n) })) } });
  const gone = await call("DELETE", { body: { ids: [id(2), id(2), id(9)] } });
  assert.deepEqual([gone.status, gone.removed, gone.cursor], [200, 1, 4]);
  wait(6000);
  const after = await call("GET", { query: { since: "3" } });
  assert.deepEqual(after.records, [{ id: id(2), seq: 4, deleted: true }]);
  assert.equal(after.count, 2);
  assert.equal(store[RECORDS].docs.find((d) => d.id === id(2)).blob, undefined);
  assert.equal((await call("DELETE", { body: { ids: [id(2)] } })).removed, 0);
  // A tombstoned id stays taken, so a stale device cannot bring it back.
  assert.equal((await call("POST", { body: { keyCheck: KEY, records: [{ id: id(2), blob: blob("back") }] } })).accepted, 0);
});

test("old tombstones are pruned", async () => {
  const { call, store, wait } = setup();
  await call("POST", { body: { keyCheck: KEY, records: [1, 2].map((n) => ({ id: id(n), blob: blob("r" + n) })) } });
  await call("DELETE", { body: { ids: [id(1)] } });
  wait(91 * 86400000);
  await call("DELETE", { body: { ids: [id(2)] } });
  assert.deepEqual(store[RECORDS].docs.map((d) => d.id), [id(2)]);
});

test("delete all removes everything and lets a new key start over", async () => {
  const { call, store, wait } = setup();
  await call("POST", { body: { keyCheck: KEY, records: [1, 2].map((n) => ({ id: id(n), blob: blob("r" + n) })) } });
  const cleared = await call("DELETE", { body: { all: true } });
  assert.deepEqual([cleared.status, cleared.removed, cleared.cursor, cleared.epoch], [200, 2, 0, 1]);
  assert.equal(store[RECORDS].docs.length, 0);
  const empty = await call("GET");
  assert.deepEqual([empty.records, empty.keyCheck, empty.count, empty.epoch], [[], null, 0, 1]);
  const fresh = await call("POST", { body: { keyCheck: OTHER, records: [{ id: id(1), blob: blob("again") }] } });
  assert.deepEqual([fresh.status, fresh.accepted, fresh.keyCheck], [200, 1, OTHER]);
  // The counter carries on, so a device with an old cursor still reads the new record.
  wait(6000);
  assert.deepEqual((await call("GET", { query: { since: "2" } })).records.map((r) => r.id), [id(1)]);
});

test("malformed requests are refused before anything is stored", async () => {
  const { call, store } = setup();
  const bad = [
    { keyCheck: "xyz", records: [] },
    { keyCheck: KEY },
    { keyCheck: KEY, records: [{ id: "x1", blob: blob("a") }] },
    { keyCheck: KEY, records: [{ id: id(1), blob: "not base64!" }] },
    { keyCheck: KEY, records: [{ id: id(1), blob: "A".repeat(8196) }] },
    { keyCheck: KEY, records: [{ id: id(1), blob: blob("a"), text: "plain" }] },
    { keyCheck: KEY, records: [{ id: id(1), blob: blob("a") }, { id: id(1), blob: blob("b") }] },
    { keyCheck: KEY, records: Array.from({ length: 501 }, (_, n) => ({ id: id(n), blob: blob("a") })) },
    { keyCheck: KEY, records: [], extra: 1 },
  ];
  for (const body of bad) assert.equal((await call("POST", { body })).status, 400, JSON.stringify(body).slice(0, 60));
  for (const body of [{}, { ids: [] }, { ids: ["nope"] }, { all: false }, { all: true, ids: [id(1)] }]) assert.equal((await call("DELETE", { body })).status, 400);
  for (const query of [{ since: "-1" }, { since: "x" }, { limit: "0" }, { limit: "501" }, { owner: "bob" }]) assert.equal((await call("GET", { query })).status, 400);
  assert.equal(store[RECORDS].docs.length + store[STATE].docs.length, 0);
});

test("the cap refuses a batch that would pass it and writes none of it", async () => {
  const { call, store } = setup();
  for (let n = 0; n < CAP; n++) store[RECORDS].docs.push({ user: "ann", id: id(n + 100), seq: n + 1, blob: "QQ==", at: new Date(0) });
  store[STATE].docs.push({ _id: "ann", seq: CAP, epoch: 0, keyCheck: KEY });
  const full = await call("POST", { body: { keyCheck: KEY, records: [{ id: id(1), blob: blob("over") }] } });
  assert.deepEqual([full.status, full.error, full.count, full.cap], [413, "full", CAP, CAP]);
  assert.equal(store[RECORDS].docs.length, CAP);
  await call("DELETE", { body: { ids: [id(100)] } });
  assert.equal((await call("POST", { body: { keyCheck: KEY, records: [{ id: id(1), blob: blob("fits") }] } })).status, 200);
});

test("one person never sees or removes another's records", async () => {
  const { call, wait } = setup();
  await call("POST", { user: "ann", body: { keyCheck: KEY, records: [{ id: id(1), blob: blob("ann") }] } });
  await call("POST", { user: "bob", body: { keyCheck: OTHER, records: [{ id: id(1), blob: blob("bob") }] } });
  wait(6000);
  assert.deepEqual((await call("GET", { user: "bob" })).records, [{ id: id(1), seq: 1, blob: blob("bob") }]);
  assert.equal((await call("DELETE", { user: "bob", body: { all: true } })).removed, 1);
  const ann = await call("GET", { user: "ann" });
  assert.deepEqual([ann.records.length, ann.keyCheck], [1, KEY]);
});

test("a storage failure answers 503 without detail", async () => {
  const handle = createHandler({ authorize: async () => ({ sub: "ann" }), connect: async () => { throw new Error("mongodb://secret"); } });
  const result = await handle({ httpMethod: "GET", headers: { authorization: "Bearer x" } });
  assert.equal(result.statusCode, 503);
  assert.ok(!result.body.includes("secret"));
});
