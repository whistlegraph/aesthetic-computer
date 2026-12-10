// Account deletion sweep, 2026.12.09
// After a purge, look everywhere for what it missed. Every collection in the
// database is read for the account's sub, email and handle, not only the ones
// the purge knows about, and so is every storage place the purge emptied.
// Whatever turns up is a remnant, named by collection and field, never by
// value, so an admin can find the gap in the deletion map without the report
// saying who the account was.
//
// What it can see: any field, at any depth, in collections small enough to
// read whole (DEEP_LIMIT); in bigger ones, only the field paths in PATHS. A
// collection that errors or runs out of time is reported as unchecked, never
// as clean.

import { KEPT_FIELDS, sotceRow } from "./account-deletion-map.mjs";

export const DEEP_LIMIT = 20_000;
export const MAX_TIME_MS = 60_000;

// Field paths searched in collections too big to read whole. Handles are only
// looked for where a handle could be.
const PATHS = [
  "_id", "user", "owner", "sub", "subs", "userSub", "from", "to", "users", "member",
  "handle", "handles", "email", "by", "author", "meta.user", "meta.user.sub",
  "meta.handle", "source.user", "_id.owner", "reporter", "signedInAs", "players.subject",
];
const HANDLE_PATHS = [
  "handle", "handles", "meta.handle", "user", "owner", "from", "to", "by", "author",
  "requester", "post.name", "props.handle", "props.by", "props.from", "players.handle", "fighters", "winner",
];
const EMAIL_PATHS = ["email", "customer.email"];

const escape = (text) => String(text).replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
const bare = (handle) => String(handle || "").replace(/^@/, "").toLowerCase();

// What to look for. The caller leaves out what stays with someone else on
// purpose, like a handle and email a Sotce Net account shares.
export function needles({ sub, handle, email }) {
  return {
    sub: String(sub || ""),
    email: String(email || "").toLowerCase(),
    handle: bare(handle),
  };
}

// The field paths in `doc` whose values name the account. Arrays add "[]".
export function matchPaths(doc, n, path = "", found = new Set()) {
  if (typeof doc === "string") {
    const lower = doc.toLowerCase();
    const key = path.split(".").at(-1) || "";
    if (n.sub && doc.includes(n.sub)) found.add(path);
    else if (n.email && lower.includes(n.email)) found.add(path);
    else if (n.handle && (lower === `@${n.handle}` || (lower === n.handle && /handle/i.test(key)))) {
      found.add(path);
    }
    return found;
  }
  if (!doc || typeof doc !== "object" || doc instanceof Date || doc._bsontype || ArrayBuffer.isView(doc)) {
    return found;
  }
  if (Array.isArray(doc)) {
    for (const item of doc) matchPaths(item, n, `${path}[]`, found);
    return found;
  }
  for (const [key, value] of Object.entries(doc)) {
    matchPaths(value, n, path ? `${path}.${key}` : key, found);
  }
  return found;
}

function fieldQuery(n) {
  const or = [];
  if (n.sub) {
    for (const p of PATHS) or.push({ [p]: n.sub });
    or.push({ _id: { $regex: `^${escape(n.sub)}` } });
  }
  if (n.email) {
    for (const p of EMAIL_PATHS) or.push({ [p]: { $regex: `^${escape(n.email)}$`, $options: "i" } });
  }
  if (n.handle) {
    for (const p of HANDLE_PATHS) or.push({ [p]: { $regex: `^@?${escape(n.handle)}$`, $options: "i" } });
  }
  return { $or: or };
}

// A document's _id, so an admin can find it, unless it names the account.
function shownId(id, n) {
  const text = id?.toHexString?.() ?? (typeof id === "object" ? JSON.stringify(id) : String(id));
  const words = text.toLowerCase().split(/[^a-z0-9._]+/);
  const names = matchPaths(text, n).size || (n.handle && words.includes(n.handle));
  return names ? "(names the account)" : text.slice(0, 40);
}

const kept = (collection, field) => Object.hasOwn(KEPT_FIELDS[collection] || {}, field.replace(/\[\]/g, ""));

// `heartbeat` runs before each collection, so a long sweep can keep its lease.
export async function sweepDatabase(db, ids, { skip = [], deepLimit = DEEP_LIMIT, maxTimeMS = MAX_TIME_MS, heartbeat } = {}) {
  const n = needles(ids);
  const listed = await db.listCollections({}, { nameOnly: true }).toArray();
  // A view only shows what is in the collections, which are swept themselves.
  const names = listed
    .filter((c) => c.type !== "view")
    .map((c) => c.name)
    .filter((name) => !name.startsWith("system.") && !skip.includes(name))
    .sort();
  const remnants = [], unchecked = [], allowed = [];
  for (const name of names) {
    await heartbeat?.();
    try {
      const collection = db.collection(name);
      const size = await collection.estimatedDocumentCount();
      const query = size <= deepLimit ? {} : fieldQuery(n);
      const hits = new Map();
      for await (const doc of collection.find(query, { maxTimeMS })) {
        const found = matchPaths(doc, n);
        // A row of the Sotce Net account, which keeps its own data.
        if (found.size && sotceRow(name, doc)) found.clear(), found.add("(Sotce Net account)");
        for (const field of found) {
          const hit = hits.get(field) || hits.set(field, { count: 0, ids: [] }).get(field);
          hit.count += 1;
          if (hit.ids.length < 5) hit.ids.push(shownId(doc._id, n));
        }
      }
      for (const [field, hit] of hits) {
        const ours = field === "(Sotce Net account)" || kept(name, field);
        (ours ? allowed : remnants).push({ collection: name, field, ...hit });
      }
    } catch (error) {
      unchecked.push({ collection: name, reason: String(error?.message || error).slice(0, 120) });
    }
  }
  return { collections: names.length, remnants, unchecked, allowed };
}

// The storage places the purge emptied, each listed again.
export async function sweepStorage(storage, places) {
  const remnants = [], unchecked = [];
  for (const { bucket, prefix, label } of places) {
    try {
      const objects = (await storage.list(bucket, prefix)).length;
      if (objects) remnants.push({ bucket, place: label, objects });
    } catch (error) {
      unchecked.push({ bucket, place: label, reason: String(error?.message || error).slice(0, 120) });
    }
  }
  return { places: places.length, remnants, unchecked };
}
