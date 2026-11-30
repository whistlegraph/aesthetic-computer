// rax-deaths, 26.11.27
// How many times each handle has died in rax, kept in the database
// (collection `rax-deaths`, one document a handle).

// GET  `api/rax-deaths?handle=jeffrey` → { handle, deaths }
// POST `api/rax-deaths` { handle, kind } → { handle, deaths }
// 🚁 A drone's deaths are its own, under its drone's name (velvet-vole), kept
// apart in `rax-drone-deaths` so a guest's name never adds to a handle's count:
// GET `?drone=velvet-vole`, POST { drone, kind } → { drone, deaths }. 26.11.30
//   Only the rax server writes: it signs with RAX_BUILDER_TOKEN, the secret it
//   already shares with lith. A page cannot count a death for anyone.

import { timingSafeEqual } from "node:crypto";
import { connect } from "../../backend/database.mjs";
import { respond } from "../../backend/http.mjs";

const KINDS = ["shot", "self", "fell", "crash", "other"];
export const cleanHandle = (raw) => {
  const handle = String(raw || "").replace(/^@/, "").toLowerCase();
  return /^[a-z0-9._-]{1,64}$/.test(handle) ? handle : null;
};
export function trusted(headers, secret = process.env.RAX_BUILDER_TOKEN) {
  const given = String(headers?.authorization || headers?.Authorization || "").replace(/^Bearer\s+/i, "");
  if (!secret || !given) return false;
  const a = Buffer.from(given), b = Buffer.from(secret);
  return a.length === b.length && timingSafeEqual(a, b);
}

export async function handler(event) {
  if (event.httpMethod === "OPTIONS") return respond(204, null);
  if (event.httpMethod === "GET") {
    const drone = cleanHandle(event.queryStringParameters?.drone);
    const handle = drone ? null : cleanHandle(event.queryStringParameters?.handle);
    if (!handle && !drone) return respond(400, { message: "A handle or a drone is required." });
    const database = await connect();
    const doc = await database.db.collection(drone ? "rax-drone-deaths" : "rax-deaths").findOne({ _id: drone || handle });
    return respond(200, { ...(drone ? { drone } : { handle }), deaths: doc?.deaths || 0 });
  }
  if (event.httpMethod !== "POST") return respond(405, { message: "GET or POST only." });
  if (!trusted(event.headers)) return respond(401, { message: "Only the rax server counts a death." });
  let body;
  try { body = JSON.parse(event.body || "{}"); } catch { return respond(400, { message: "Malformed body." }); }
  const drone = cleanHandle(body.drone);
  const handle = drone ? null : cleanHandle(body.handle);
  if (!handle && !drone) return respond(400, { message: "A handle or a drone is required." });
  const kind = KINDS.includes(body.kind) ? body.kind : "other";
  const database = await connect();
  const doc = await database.db.collection(drone ? "rax-drone-deaths" : "rax-deaths").findOneAndUpdate(
    { _id: drone || handle },
    { $inc: { deaths: 1, [`kinds.${kind}`]: 1 }, $set: { last: new Date() }, $setOnInsert: { first: new Date() } },
    { upsert: true, returnDocument: "after" },
  );
  return respond(200, { ...(drone ? { drone } : { handle }), deaths: (doc?.value ?? doc)?.deaths || 1 });
}
