// Speak a @prutti or @jeffrey chat message aloud in its author’s consented voice
// clone, with per-word timing for the karaoke highlight in chat/laklok.
//
//   GET /api/pruttivox?id=<chat message id>
//   → { audio, duration, words: [{ i, s, e }], text }
//
// The message id must belong to a supported author. The text is read from the
// database, never from the caller, so this can't become an open TTS
// proxy. Renders cache to Spaces keyed by voice + spoken text, so each
// message costs ElevenLabs once. Voice consent + veto gates live in
// marketing/klokkentales/SCORE.md.

import { chatText } from "../../../shared/chat-filter.mjs";
import { cachedVoiceSample, chatSampleRequest } from "../../backend/voice-sample.mjs";
import { connect, ObjectId } from "../../backend/database.mjs";
import { respond } from "../../backend/http.mjs";

export async function handler(event) {
  if (event.httpMethod === "OPTIONS") return respond(204, null);
  if (event.httpMethod !== "GET")
    return respond(405, { message: "Method Not Allowed" });

  const id = event.queryStringParameters?.id;
  if (!id || !ObjectId.isValid(id))
    return respond(400, { message: "Invalid message id." });


  const database = await connect();
  try {
    let msg = null, channel;
    for (const collection of ["chat-clock", "chat-system"]) {
      msg = await database.db
        .collection(collection)
        .findOne({ _id: new ObjectId(id) });
      if (msg) { channel = collection; break; }
    }
    if (!msg || msg.deleted || !msg.user || !msg.text)
      return respond(404, { message: "No such message." });

    // One handle can carry several sister auth-provider ids — match them all.
    const account = await database.db.collection("@handles").findOne({ _id: msg.user }, { projection: { handle: 1 } });
    const speaker = account?.handle?.toLowerCase();
    if (speaker !== "jeffrey" && speaker !== "prutti") return respond(403, { message: "No chat voice for this author." });

    if (channel === "chat-system" && await database.db.collection("chat-system-mutes").findOne({ user: msg.user })) {
      return respond(404, { message: "No such message." });
    }
    const text = chatText(channel, msg.text);
    // Spoken text: the displayed tokens with unreadable ones swapped out,
    // 1:1 by index so the client can highlight the displayed word.
    const tokens = [...text.matchAll(/\S+/g)].map((m) => m[0]);
    if (!tokens.length) return respond(422, { message: "Nothing to say." });
    const spoken = tokens
      .map((t) => (/^(https?:\/\/|www\.)/i.test(t) ? "link" : t))
      .join(" ");

    const sample = await cachedVoiceSample(database.db, chatSampleRequest(speaker, spoken, id));
    return respond(200, { ...sample, text });
  } catch (error) {
    console.error("Pruttivox failed:", error);
    return respond(error.statusCode || 500, { message: error.statusCode ? error.message : "Voice unavailable." });
  } finally {
    await database.disconnect();
  }
}
