// Aesel's memory of a person, kept so it follows them between their devices.
// Every record arrives already encrypted under a key only that person holds.
// This stores the ciphertext, an order to read it back in, and nothing else:
// no plaintext, no handle, no session, and a blob is never logged.
//
// GET    ?since=<seq>&limit=<n>   records after a cursor, oldest first
// POST   {keyCheck, records}      add records; a known id is left as it is
// DELETE {ids} | {all:true}       tombstone some, or remove everything
export const RECORDS = "aesel-memory-private";
export const STATE = "aesel-memory-state-private";
export const CAP = 8000;            // live records one person may keep
export const BATCH = 500;           // records in one request
export const BLOB_MAX = 8192;       // base64 characters in one record
export const BODY_MAX = 5 << 20;    // bytes in one request body
const DAY = 86400000;
const TOMBSTONE_DAYS = 90;
// A record gets its seq before it is inserted, so for a moment a lower seq can
// be missing while a higher one is readable. A reader's cursor stops short of
// anything this young and reads it again next time.
const SETTLE_MS = 5000;
const ID = /^[tn][0-9a-f]{14,32}$/;
const BLOB = /^[A-Za-z0-9+/]+={0,2}$/;
const KEY_CHECK = /^[0-9a-f]{8,64}$/;

const reply = (statusCode, value) => ({ statusCode, headers: {
  "Content-Type": "application/json; charset=utf-8", "Cache-Control": "private, no-store",
  "Access-Control-Allow-Origin": "*", "Access-Control-Allow-Methods": "GET, POST, DELETE, OPTIONS",
  "Access-Control-Allow-Headers": "Authorization, Content-Type",
}, body: value === null ? "" : JSON.stringify(value) });

export async function ensureMemoryIndexes(db) {
  const records = db.collection(RECORDS);
  await records.createIndex({ user: 1, id: 1 }, { name: "aesel_memory_user_id", unique: true });
  await records.createIndex({ user: 1, seq: 1 }, { name: "aesel_memory_user_seq" });
}

// Driver 5 wraps the document in {value}; driver 6 returns it bare.
const found = (result) => (result && "value" in result && "ok" in result ? result.value : result);

// The request body as an object, or null when it is not one.
function parseBody(event) {
  let body = event.body;
  if (event.isBase64Encoded && typeof body === "string") body = Buffer.from(body, "base64").toString("utf8");
  if (typeof body === "string") {
    if (Buffer.byteLength(body) > BODY_MAX) return { tooLarge: true };
    try { body = JSON.parse(body || "{}"); } catch { return null; }
  }
  return body && typeof body === "object" && !Array.isArray(body) ? body : null;
}

const only = (value, keys) => Object.keys(value).every((key) => keys.includes(key));

export function createHandler({ authorize, connect, now = () => new Date() } = {}) {
  const initialized = new WeakSet();
  return async (event) => {
    if (event.httpMethod === "OPTIONS") return reply(204, null);
    if (!["GET", "POST", "DELETE"].includes(event.httpMethod)) return reply(405, { error: "GET, POST or DELETE required" });
    const authorization = event.headers?.authorization ?? event.headers?.Authorization;
    if (!authorization) return reply(401, { error: "Sign in to use memory" });
    let user;
    try { user = await authorize({ authorization }); } catch { return reply(503, { error: "Could not verify authentication" }); }
    if (typeof user?.sub !== "string" || !user.sub) return reply(401, { error: "Invalid sign-in" });
    const owner = user.sub;

    // Check the whole request before connecting or writing anything.
    let since = 0, limit = 200, keyCheck, incoming, ids, all = false;
    if (event.httpMethod === "GET") {
      const args = event.queryStringParameters || {};
      if (!only(args, ["since", "limit"])) return reply(400, { error: "Unexpected query" });
      if (args.since !== undefined) since = /^\d{1,15}$/.test(String(args.since)) ? Number(args.since) : NaN;
      if (args.limit !== undefined) limit = /^\d{1,4}$/.test(String(args.limit)) ? Number(args.limit) : NaN;
      if (!Number.isSafeInteger(since) || since < 0) return reply(400, { error: "Invalid since" });
      if (!Number.isSafeInteger(limit) || limit < 1 || limit > BATCH) return reply(400, { error: `limit is 1 to ${BATCH}` });
    } else {
      const body = parseBody(event);
      if (body?.tooLarge) return reply(413, { error: "Request too large" });
      if (!body) return reply(400, { error: "JSON object required" });
      if (event.httpMethod === "POST") {
        if (!only(body, ["keyCheck", "records"])) return reply(400, { error: "Unexpected field" });
        if (typeof body.keyCheck !== "string" || !KEY_CHECK.test(body.keyCheck)) return reply(400, { error: "Invalid keyCheck" });
        if (!Array.isArray(body.records) || body.records.length > BATCH) return reply(400, { error: `records is a list of at most ${BATCH}` });
        const seen = new Set();
        for (const record of body.records) {
          if (!record || typeof record !== "object" || Array.isArray(record) || !only(record, ["id", "blob"])) return reply(400, { error: "Invalid record" });
          if (typeof record.id !== "string" || !ID.test(record.id)) return reply(400, { error: "Invalid record id" });
          if (typeof record.blob !== "string" || !record.blob || record.blob.length > BLOB_MAX || !BLOB.test(record.blob)) return reply(400, { error: "Invalid record blob" });
          if (seen.has(record.id)) return reply(400, { error: "Repeated record id" });
          seen.add(record.id);
        }
        keyCheck = body.keyCheck; incoming = body.records;
      } else {
        if (!only(body, ["ids", "all"])) return reply(400, { error: "Unexpected field" });
        all = body.all === true;
        if (body.all !== undefined && !all) return reply(400, { error: "all must be true" });
        if (all && body.ids !== undefined) return reply(400, { error: "Give ids or all, not both" });
        if (!all) {
          if (!Array.isArray(body.ids) || !body.ids.length || body.ids.length > BATCH) return reply(400, { error: `ids is a list of 1 to ${BATCH}` });
          if (!body.ids.every((id) => typeof id === "string" && ID.test(id))) return reply(400, { error: "Invalid record id" });
          ids = [...new Set(body.ids)];
        }
      }
    }

    let database;
    try {
      database = await connect();
      const db = database.db;
      if (!initialized.has(db)) { await ensureMemoryIndexes(db); initialized.add(db); }
      const records = db.collection(RECORDS), states = db.collection(STATE);
      const live = { user: owner, deleted: { $ne: true } };
      // Take `count` sequence numbers for this person and return the last one.
      const reserve = async (count) => found(await states.findOneAndUpdate(
        { _id: owner }, { $inc: { seq: count } }, { upsert: true, returnDocument: "after" })).seq;

      if (event.httpMethod === "GET") {
        const state = await states.findOne({ _id: owner });
        const rows = await records.find({ user: owner, seq: { $gt: since } }).sort({ seq: 1 }).limit(limit + 1).toArray();
        const page = rows.slice(0, limit);
        const settled = now().getTime() - SETTLE_MS;
        let cursor = since;
        for (const row of page) {
          if ((row.at instanceof Date ? row.at.getTime() : 0) > settled) break;
          cursor = row.seq;
        }
        return reply(200, {
          records: page.map((row) => (row.deleted ? { id: row.id, seq: row.seq, deleted: true } : { id: row.id, seq: row.seq, blob: row.blob })),
          cursor, more: rows.length > limit && cursor > since,
          keyCheck: state?.keyCheck ?? null, epoch: state?.epoch ?? 0,
          count: await records.countDocuments(live),
        });
      }

      if (event.httpMethod === "POST") {
        // The first key to write is the key of record until the person clears everything.
        await states.updateOne({ _id: owner }, { $setOnInsert: { seq: 0, epoch: 0 } }, { upsert: true })
          .catch((error) => { if (error?.code !== 11000) throw error; });
        await states.updateOne({ _id: owner, keyCheck: { $exists: false } }, { $set: { keyCheck } });
        const state = await states.findOne({ _id: owner });
        if (state?.keyCheck !== keyCheck) return reply(409, { error: "key-mismatch" });
        const known = new Set((await records.find({ user: owner, id: { $in: incoming.map((r) => r.id) } }).toArray()).map((row) => row.id));
        const fresh = incoming.filter((record) => !known.has(record.id));
        if (!fresh.length) return reply(200, { accepted: 0, cursor: state.seq ?? 0, keyCheck, epoch: state.epoch ?? 0 });
        const count = await records.countDocuments(live);
        if (count + fresh.length > CAP) return reply(413, { error: "full", count, cap: CAP });
        const last = await reserve(fresh.length), at = now();
        const rows = fresh.map((record, index) => ({ user: owner, id: record.id, seq: last - fresh.length + 1 + index, blob: record.blob, at }));
        let accepted = rows.length;
        try { await records.insertMany(rows, { ordered: false }); }
        catch (error) {
          // Another device sent the same id at the same moment: theirs stays.
          if (error?.code !== 11000) throw error;
          accepted = error.result?.insertedCount ?? error.insertedCount ?? 0;
        }
        return reply(200, { accepted, cursor: last, keyCheck, epoch: state.epoch ?? 0 });
      }

      if (all) {
        const removed = await records.countDocuments(live);
        await records.deleteMany({ user: owner });
        // The counter stays so a device that read before the clear still reads
        // on after it; the epoch tells that device to drop what it synced.
        await states.updateOne({ _id: owner }, { $unset: { keyCheck: "" }, $inc: { epoch: 1 }, $set: { clearedAt: now() } });
        const state = await states.findOne({ _id: owner });
        return reply(200, { removed, cursor: 0, epoch: state?.epoch ?? 0 });
      }
      const targets = await records.find({ user: owner, id: { $in: ids }, deleted: { $ne: true } }).toArray();
      const at = now();
      let removed = 0, cursor;
      if (targets.length) {
        cursor = await reserve(targets.length);
        for (const [index, row] of targets.entries()) {
          const result = await records.updateOne({ user: owner, id: row.id, deleted: { $ne: true } },
            { $set: { deleted: true, deletedAt: at, at, seq: cursor - targets.length + 1 + index }, $unset: { blob: "" } });
          removed += result.modifiedCount ?? 0;
        }
      } else cursor = (await states.findOne({ _id: owner }))?.seq ?? 0;
      await records.deleteMany({ user: owner, deleted: true, deletedAt: { $lt: new Date(at.getTime() - TOMBSTONE_DAYS * DAY) } });
      return reply(200, { removed, cursor });
    } catch { return reply(503, { error: "Memory storage unavailable" }); }
    finally { if (database?.disconnect) await database.disconnect().catch(() => {}); }
  };
}

// One handler for the process, so the indexes are checked once per database.
let serving;
export async function handler(event) {
  serving ||= Promise.all([
    import("../../backend/authorization.mjs"), import("../../backend/database.mjs"),
  ]).then(([{ authorize }, { connect }]) => createHandler({ authorize, connect }));
  return (await serving)(event);
}
