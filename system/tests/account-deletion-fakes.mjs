// Fakes for the account deletion tests: a small in-memory Mongo, Redis,
// Spaces, Auth0 and mail, and a world with one account to delete (SUB) and
// one to leave alone (OTHER). Shared by account-deletion.test.mjs and
// account-deletion-coverage.test.mjs; nothing here reaches a real service.

export const DAY = 24 * 60 * 60 * 1000;
export const T0 = new Date("2026-09-26T12:00:00Z");
export const later = (ms) => new Date(T0.getTime() + ms);

// ── A small Mongo: enough query and update operators for the job ──
// A dotted key reaches into arrays of documents, as Mongo's does.
const step = (v, k) => (v == null ? undefined : Array.isArray(v) && !/^\d+$/.test(k) ? v.map((x) => x?.[k]) : v[k]);
const path = (doc, key) => key.split(".").reduce(step, doc);
function setPath(doc, key, value) {
  const keys = key.split(".");
  let node = doc;
  for (const k of keys.slice(0, -1)) node = node[k] ??= {};
  node[keys.at(-1)] = value;
}
function unsetPath(doc, key) {
  const keys = key.split(".");
  let node = doc;
  for (const k of keys.slice(0, -1)) if (!(node = node?.[k])) return;
  delete node[keys.at(-1)];
}
function test1(value, cond) {
  if (cond && typeof cond === "object" && !(cond instanceof Date) && !Array.isArray(cond)) {
    return Object.entries(cond).every(([op, arg]) => {
      if (op === "$in") return arg.some((a) => test1(value, a));
      if (op === "$ne") return !test1(value, arg);
      if (op === "$lte") return value != null && value <= arg;
      if (op === "$gt") return value != null && value > arg;
      if (op === "$regex") return [].concat(value).some((v) => typeof v === "string" && new RegExp(arg, cond.$options).test(v));
      if (op === "$options") return true;
      throw new Error(`fake mongo: ${op}`);
    });
  }
  if (Array.isArray(value)) return value.some((v) => test1(v, cond));
  if (value instanceof Date && cond instanceof Date) return value.getTime() === cond.getTime();
  return value === cond;
}
function matches(doc, query) {
  return Object.entries(query).every(([key, cond]) =>
    key === "$or" ? cond.some((q) => matches(doc, q)) : test1(path(doc, key), cond),
  );
}
function apply(doc, update, inserting) {
  for (const [op, fields] of Object.entries(update)) {
    for (const [key, value] of Object.entries(fields)) {
      if (op === "$set" || (op === "$setOnInsert" && inserting)) setPath(doc, key, value);
      else if (op === "$unset") unsetPath(doc, key);
      else if (op === "$inc") setPath(doc, key, (path(doc, key) || 0) + value);
    }
  }
}
export function fakeDb(seed = {}) {
  const data = new Map(Object.entries(structuredClone(seed)));
  // Every collection something wrote to, for the coverage test.
  const writes = new Set();
  const WRITES = ["insertOne", "replaceOne", "updateOne", "updateMany", "deleteOne", "deleteMany", "findOneAndUpdate"];
  const collection = (name) => {
    if (!data.has(name)) data.set(name, []);
    const docs = () => data.get(name);
    const keep = (fn) => data.set(name, docs().filter(fn));
    const found = (q) => structuredClone(docs().filter((d) => matches(d, q)));
    const methods = {
      findOne: async (q) => structuredClone(docs().find((d) => matches(d, q)) ?? null),
      find: (q) => ({
        toArray: async () => found(q),
        async *[Symbol.asyncIterator]() { yield* found(q); },
      }),
      estimatedDocumentCount: async () => docs().length,
      insertOne: async (doc) => {
        if (docs().some((d) => d._id === doc._id)) throw Object.assign(new Error("dup"), { code: 11000 });
        // @handles has a unique index on `handle` (handle.mjs).
        if (name === "@handles" && docs().some((d) => d.handle === doc.handle)) {
          throw Object.assign(new Error("dup handle"), { code: 11000 });
        }
        docs().push(structuredClone(doc));
      },
      replaceOne: async (q, doc, { upsert } = {}) => {
        const i = docs().findIndex((d) => matches(d, q));
        const next = { ...structuredClone(doc), _id: i >= 0 ? docs()[i]._id : q._id ?? doc._id };
        if (i >= 0) docs()[i] = next;
        else if (upsert) docs().push(next);
      },
      updateOne: async (q, u, { upsert } = {}) => {
        const doc = docs().find((d) => matches(d, q));
        if (doc) apply(doc, u, false);
        else if (upsert) {
          const fresh = { ...q };
          apply(fresh, u, true);
          docs().push(fresh);
        }
        return { matchedCount: doc ? 1 : 0 };
      },
      updateMany: async (q, u) => docs().filter((d) => matches(d, q)).forEach((d) => apply(d, u, false)),
      deleteOne: async (q) => {
        const i = docs().findIndex((d) => matches(d, q));
        if (i >= 0) docs().splice(i, 1);
        return { deletedCount: i >= 0 ? 1 : 0 };
      },
      deleteMany: async (q) => {
        const before = docs().length;
        keep((d) => !matches(d, q));
        return { deletedCount: before - docs().length };
      },
      findOneAndUpdate: async (q, u, { sort } = {}) => {
        const found = docs().filter((d) => matches(d, q));
        if (sort) {
          const [[key, dir]] = Object.entries(sort);
          found.sort((a, b) => (path(a, key) > path(b, key) ? dir : -dir));
        }
        if (!found[0]) return null;
        apply(found[0], u, false);
        return structuredClone(found[0]);
      },
    };
    for (const method of WRITES) {
      const write = methods[method];
      methods[method] = (...args) => (writes.add(name), write(...args));
    }
    return methods;
  };
  return {
    collection,
    writes,
    listCollections: () => ({ toArray: async () => [...data.keys()].map((name) => ({ name })) }),
    all: (name) => structuredClone(data.get(name) || []),
  };
}

export function fakeDeps(db, { atproto = () => ({ deleted: true }), sotce = null, files = { user: [`${SUB}/painting/p1.png`, `${OTHER}/painting/p2.png`] } } = {}) {
  const calls = [];
  const kv = new Map();
  const deps = {};
  const hashFor = (name) => (kv.has(name) ? kv.get(name) : kv.set(name, new Map()).get(name));
  const glob = (pattern) =>
    new RegExp(`^${pattern.replace(/[.+?^${}()|[\]\\]/g, "\\$&").replace(/\*/g, ".*")}$`);
  // Spaces, by bucket: a set of keys that deletes really remove.
  const objects = new Map(Object.entries(files).map(([bucket, keys]) => [bucket, new Set(keys)]));
  const bucket = (name) => objects.get(name) || objects.set(name, new Set()).get(name);
  const remove = (name, keep) => {
    const before = bucket(name).size;
    for (const key of [...bucket(name)]) if (!keep(key)) bucket(name).delete(key);
    return before - bucket(name).size;
  };
  return Object.assign(deps, {
    calls,
    admin: [],
    kvStore: kv,
    objects,
    db,
    log() {},
    kv: {
      connect: async () => {},
      del: async (name, key) => hashFor(name).delete(key),
      scan: async (name, match) => [...hashFor(name).keys()].filter((k) => glob(match).test(k)),
    },
    storage: {
      deleteKeys: async (name, keys) => (calls.push(["deleteKeys", name, ...keys]), remove(name, (k) => !keys.includes(k)), keys.length),
      deletePrefix: async (name, prefix) => (calls.push(["deletePrefix", name, prefix]), remove(name, (k) => !k.startsWith(prefix))),
      list: async (name, prefix) =>
        [...bucket(name)].filter((key) => key.startsWith(prefix)).map((key) => ({ key, size: 10, url: `https://example/${key}` })),
    },
    stripe: { forget: async (email) => (calls.push(["stripe", email]), 1) },
    chat: { erase: async (sub) => (calls.push(["chat", sub]), true) },
    ipfs: { unpin: async (cid) => (calls.push(["unpin", cid]), true) },
    bluesky: { deletePost: async (rkey) => (calls.push(["bluesky", rkey]), true) },
    sidecar: { enabled: false },
    atproto: { deleteAccount: async () => (calls.push(["atproto"]), atproto()) },
    auth0: {
      sotceSister: async () => !!sotce,
      sotceSub: async () => sotce,
      remove: async (sub) => (calls.push(["identity", sub]), true),
    },
    lock: async (sub) => {
      if (deps.lockFails) throw new Error("redis down");
      calls.push(["lock", sub]);
    },
    unlock: async (sub, options = {}) => {
      if (deps.unlockFails) throw new Error("auth0 down");
      calls.push(["unlock", sub, !!options.identityDeleted]);
    },
    mail: {
      scheduled: async (m) => (calls.push(["mail:scheduled", m.to, m.restoreToken]), true),
      completed: async (m) => (calls.push(["mail:completed", m.to]), true),
      // The admins' notices, kept apart so the person's mail order still reads.
      admin: async (m) => (deps.admin.push(m), true),
    },
  });
}

export const SUB = "auth0|me";
export const OTHER = "auth0|them";
export const user = { sub: SUB, email: "me@example.com", email_verified: true };

export function world() {
  return {
    "@handles": [{ _id: SUB, handle: "me" }, { _id: OTHER, handle: "them" }],
    users: [{ _id: SUB, code: "ac12345" }, { _id: OTHER, code: "ac99999" }],
    paintings: [{ user: SUB, code: "p1" }, { user: OTHER, code: "p2" }],
    moods: [{ user: SUB, mood: "hi", bluesky: { rkey: "rk1" } }],
    tapes: [{ user: SUB, code: "t1" }],
    "chat-system": [{ user: SUB, text: "hello" }, { user: OTHER, text: "hey" }],
    "chat-clock": [{ user: SUB, text: "tick" }],
    "account-activity": [{ user: SUB, tenant: "aesthetic", action: "note_played" }, { user: OTHER, tenant: "aesthetic", action: "piece_opened" }, { user: SUB, tenant: "sotce", action: "piece_opened" }],
    logs: [{ users: [SUB], text: "hi @me" }, { users: [OTHER], text: "hi @them" }],
    "device-creds": [{ _id: SUB, claudeToken: "sk-ant-x", githubPat: "ghp_x" }],
    "news-posts": [{ user: SUB, code: "n1" }],
    kidlisp: [
      { user: SUB, code: "gone", source: "(wipe red)" },
      { user: SUB, code: "minted", source: "(ink)", kept: { tokenId: 7, keptBy: SUB } },
      { user: SUB, code: "shared", source: "(line)" },
      { user: OTHER, code: "theirs", source: "(embed $shared)" },
    ],
    "ac-credit-wallets": [{ _id: SUB, balance: 5 }],
    "braincell-entries": [{ _id: "e1", user: SUB, kind: "issue", amount: 5 }],
    "walkieware-threads": [
      { _id: "my-thread", owner: SUB, code: "wgMine", ledger: { head: 1, versions: [{ id: 1, source: "(wipe red)", request: "red please" }] } },
      { _id: "their-thread", owner: OTHER, code: "wgOther", ledger: { head: 1, versions: [{ id: 1, source: "(wipe blue)", request: "blue please" }] } },
    ],
    "whistlegraph-roblox-rooms": [
      { _id: SUB, revision: 1, room: { name: "my room" } },
      { _id: OTHER, revision: 3, room: { name: "their room" } },
    ],
    boots: [{ meta: { user: { sub: SUB, handle: "@me" } }, server: { ip: "1.2.3.4", country: "US" } }],
  };
}
