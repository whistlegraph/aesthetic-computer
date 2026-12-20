// node --experimental-test-module-mocks --test system/tests/chat-filter.test.mjs
import assert from "node:assert/strict";
import { mock, test } from "node:test";

const rows = [
  { _id: "sent", user: "me", text: "hey Ph4g07", when: new Date(6) },
  { _id: "relay", from: "www.ph4g07", text: "hey f.a.g.g.0.t", when: new Date(5), via: "youtube" },
  { _id: "quiet", user: "muted", text: "hey secret", when: new Date(4) },
  { _id: "deleted", user: "me", text: "old contents", deleted: true, when: new Date(3) },
];
const clock = [{ _id: "clock", user: "me", text: "hey fuck", when: new Date(2) }];
const handles = [{ _id: "me", handle: "jeffrey" }, { _id: "muted", handle: "Ph4g07" }];
const cacheKeys = [], spoken = [], codes = [];
const collections = {
  "chat-system": rows, "chat-clock": clock, "@handles": handles,
  "chat-system-mutes": [{ user: "muted" }], hearts: [],
};

const db = { collection(name) {
  assert.ok(Object.hasOwn(collections, name), name);
  const items = collections[name];
  return {
    find(query) {
      let results = items.filter((row) =>
        (!query.text || new RegExp(query.text.$regex, "i").test(row.text)) &&
        (!query.deleted || !row.deleted) &&
        (!query.user?.$in || query.user.$in.includes(row.user)) &&
        (!query._id?.$in || query._id.$in.includes(row._id)));
      return {
        sort() { return this; },
        limit(n) { results = results.slice(0, n); return this; },
        toArray: async () => structuredClone(results),
      };
    },
    findOne: async (q) => items.find((row) => q.user ? row.user === q.user : row._id === String(q._id)),
    aggregate: () => ({ toArray: async () => [] }),
  };
} };
mock.module("../backend/database.mjs", { exports: {
  connect: async () => ({ db, disconnect() {} }),
  ObjectId: class extends String { static isValid() { return true; } },
} });
mock.module("../backend/cache.mjs", { exports: {
  CACHE_TTLS: { CHAT: 120 },
  getOrCompute: (key, load) => { cacheKeys.push(key); return load(); },
} });
mock.module("../backend/chat-code.mjs", { exports: {
  ensureChatCode: async (_db, _room, id) => { codes.push(id); return "test"; },
  chatRoom: (instance) => instance,
} });
mock.module("../backend/voice-sample.mjs", { exports: {
  chatSampleRequest: (speaker, text) => { spoken.push({ speaker, text }); return {}; },
  cachedVoiceSample: async () => ({ audio: "local" }),
} });
const { handler: history } = await import("../netlify/functions/chat-messages.mjs");
const { handler: voice } = await import("../netlify/functions/pruttivox.mjs");
const get = (handler, params) => handler({ httpMethod: "GET", queryStringParameters: params });

test("history filters each room independently, masks muted text, and keeps soft deletes private", async () => {
  const result = await get(history, { instance: "all" });
  assert.equal(result.statusCode, 200);
  const { messages } = JSON.parse(result.body);
  assert.deepEqual(messages.map(({ id, from, text }) => [id, from, text]), [
    ["clock", "@jeffrey", "hey fuck"],
    ["deleted", "@jeffrey", "[deleted]"],
    ["quiet", "@______", "___ ______"],
    ["relay", "www.______", "hey ___________"],
    ["sent", "@jeffrey", "hey ______"],
  ]);
  assert.deepEqual(codes, ["clock", "sent"]);
  assert.match(cacheKeys.at(-1), /:v4:/);
  assert.equal(rows[0].text, "hey Ph4g07");
});

test("search cannot confirm muted or filtered originals", async () => {
  for (const q of ["secret", "ph4g07", "old contents"]) {
    const result = await get(history, { instance: "all", q });
    assert.deepEqual(JSON.parse(result.body).messages, []);
    assert.equal(JSON.parse(result.body).nextBefore, null);
    assert.ok(!cacheKeys.at(-1).includes(q));
  }
  const result = await get(history, { instance: "all", q: "hey" });
  assert.deepEqual(JSON.parse(result.body).messages.map((m) => m.id), ["sent", "relay", "clock"]);
});

test("read-aloud uses the displayed words and skips deleted and muted rows before synthesis", async () => {
  assert.equal(JSON.parse((await get(voice, { id: "sent" })).body).text, "hey ______");
  assert.equal(JSON.parse((await get(voice, { id: "clock" })).body).text, "hey fuck");
  assert.equal((await get(voice, { id: "deleted" })).statusCode, 404);
  handles[1].handle = "prutti";
  try {
    assert.equal((await get(voice, { id: "quiet" })).statusCode, 404);
  } finally {
    handles[1].handle = "Ph4g07";
  }
  assert.deepEqual(spoken.map((s) => s.text), ["hey ______", "hey fuck"]);
});
