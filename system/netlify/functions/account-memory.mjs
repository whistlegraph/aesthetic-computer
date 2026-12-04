import { respond } from "../../backend/http.mjs";

// One bounded notebook per account and feature. The bearer alone selects the owner.
const scopes = new Set(["rax-radio", "aesel", "bots"]);
const headers = { "Cache-Control": "private, no-store", "Access-Control-Allow-Methods": "GET, POST, DELETE, OPTIONS" };
const reply = (code, data) => respond(code, data, headers);

export function createMemoryHandler({ authorize, connect }) {
  return async event => {
    const method = event.httpMethod;
    if (method === "OPTIONS") return reply(204, "");
    if (!["GET", "POST", "DELETE"].includes(method)) return reply(405, { error: "Unsupported method" });
    const query = event.queryStringParameters || {};
    if (!scopes.has(query.scope) || Object.keys(query).length !== 1) return reply(400, { error: "Choose a memory scope" });
    let note;
    if (method === "POST") {
      if (event.isBase64Encoded || typeof event.body !== "string" || Buffer.byteLength(event.body) > 4096)
        return reply(400, { error: "Invalid note" });
      try { note = JSON.parse(event.body); } catch { return reply(400, { error: "Invalid JSON" }); }
      if (typeof note?.key !== "string" || !/^[a-z0-9_-]{1,80}$/i.test(note.key) ||
          typeof note.text !== "string" || !note.text.trim() || note.text.length > 600 ||
          Object.keys(note).some(k => !["key", "text"].includes(k))) return reply(400, { error: "Invalid note" });
    }
    let database;
    try {
      const user = await authorize(event.headers || {});
      if (typeof user?.sub !== "string" || !user.sub) return reply(401, { error: "Sign in to access your memories" });
      database = await connect();
      const collection = database.db.collection("account-memories");
      const id = { owner: user.sub, scope: query.scope };
      const filter = { _id: id };
      if (method === "DELETE") {
        await collection.deleteOne(filter);
        return reply(204, "");
      }
      if (note) {
        // A duplicate key keeps the first note, including when two preparers race.
        const notes = { $ifNull: ["$notes", []] };
        const entry = { key: note.key, text: note.text.trim(), at: new Date() };
        const doc = await collection.findOneAndUpdate(filter, [{ $set: { notes: { $cond: [
          { $in: [note.key, { $ifNull: ["$notes.key", []] }] }, notes,
          { $slice: [{ $concatArrays: [notes, { $literal: [entry] }] }, -32] },
        ] } } }], { upsert: true, returnDocument: "after", includeResultMetadata: false });
        return reply(200, { notes: doc.notes });
      }
      const doc = await collection.findOne(filter, { projection: { notes: 1 } });
      return reply(200, { notes: doc?.notes || [] });
    } catch { return reply(503, { error: "Account memory unavailable" }); }
    finally { if (database) await database.disconnect(); }
  };
}

export async function handler(event) {
  const [{ authorize }, { connect }] = await Promise.all([
    import("../../backend/authorization.mjs"), import("../../backend/database.mjs"),
  ]);
  return createMemoryHandler({ authorize, connect })(event);
}
