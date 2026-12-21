// Chat messages in the reader's language, for the translate chip in chat and
// laklok.
//
//   GET /api/chat-translate?ids=<id>,<id>…&to=en
//   → { to, messages: { <id>: { lang: "da", text: "…" } | { lang: "en" } | { lang: null } } }
//
// `text` is present only when the message is not already in `to`. Ids only:
// the words come from the chat collections (see backend/chat-translate.mjs).

import { connect, ObjectId } from "../../backend/database.mjs";
import { respond } from "../../backend/http.mjs";
import { LANGS, MAX_IDS, translations } from "../../backend/chat-translate.mjs";

export async function handler(event) {
  if (event.httpMethod === "OPTIONS") return respond(204, null);
  if (event.httpMethod !== "GET") return respond(405, { message: "Method Not Allowed" });

  const q = event.queryStringParameters || {};
  if (!Object.hasOwn(LANGS, q.to || "")) return respond(400, { message: "Unknown language." });
  const ids = [...new Set(String(q.ids || "").split(","))]
    .filter((id) => /^[0-9a-f]{24}$/i.test(id))
    .slice(0, MAX_IDS)
    .map((id) => new ObjectId(id));
  if (!ids.length) return respond(400, { message: "No message ids." });

  const database = await connect();
  try {
    const messages = await translations(database.db, ids, q.to);
    return respond(200, { to: q.to, messages });
  } catch (error) {
    console.error("🌐 chat-translate failed:", error);
    return respond(500, { message: "Translation unavailable." });
  } finally {
    await database.disconnect();
  }
}
