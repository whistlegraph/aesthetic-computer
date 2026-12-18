import { openDB } from "../dep/idb.js";

/* #region 🏁 todo
 - [] Is the await dbPromise being everywhere / initialization actually correct?
#endregion */

let dbPromise;

// This is wrapped in a try because sometimes IDB is unavailable like
// in sandboxed iframes. 23.02.02.14.47
// const sandboxed = self === self.top;

try {
  dbPromise = openDB("keyval-store", 1, {
    upgrade(db) {
      db.createObjectStore("keyval");
    },
  });
} catch (err) {
  // console.warn(err);
}

const paintingRecord = "painting:record";

// Keep the original array as the base so existing drawings open without a
// migration. Each further step is one indexed entry, ordered by step number.
// The first timestamp keeps a late write from another drawing out of this one.
async function appendPaintingStep({ start, index, step }) {
  const db = await dbPromise;
  return db?.put("keyval", step, [paintingRecord, start, index]);
}

async function get(key) {
  const db = await dbPromise;
  if (!db || key !== paintingRecord) return db?.get("keyval", key);
  const tx = db.transaction("keyval");
  const base = await tx.store.get(key);
  const start = base?.[0]?.timestamp;
  if (!start) return base;
  const suffix = IDBKeyRange.bound([key, start, base.length], [key, start, Infinity]);
  return base.concat(await tx.store.getAll(suffix));
}

// Starting or clearing a drawing replaces its base and its suffix atomically.
async function replacePaintingRecord(db, val) {
  const tx = db.transaction("keyval", "readwrite");
  const allSteps = IDBKeyRange.bound([paintingRecord], [paintingRecord, []]);
  await Promise.all([
    tx.store.delete(allSteps),
    val === undefined ? tx.store.delete(paintingRecord) : tx.store.put(val, paintingRecord),
    tx.done,
  ]);
}

async function set(key, val) {
  const db = await dbPromise;
  if (db && key === paintingRecord) return replacePaintingRecord(db, val);
  return db?.put("keyval", val, key);
}

async function del(key) {
  const db = await dbPromise;
  if (db && key === paintingRecord) return replacePaintingRecord(db);
  return db?.delete("keyval", key);
}

async function clear() {
  return (await dbPromise)?.clear("keyval");
}

async function keys() {
  const keys = await (await dbPromise)?.getAllKeys("keyval");
  // Internal steps are part of one public key. Piece namespaces expect strings.
  return keys?.filter(k => !Array.isArray(k) || k[0] !== paintingRecord);
}

export { get, set, del, clear, keys, appendPaintingStep };
