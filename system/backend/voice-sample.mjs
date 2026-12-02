import { createHash, randomUUID } from "node:crypto";
import { setTimeout as delay } from "node:timers/promises";
import { S3Client, GetObjectCommand, PutObjectCommand } from "@aws-sdk/client-s3";
import { VOICE, MODEL, wordTimes } from "./scream.mjs";
import { voiceMoods, glyphName } from "../public/aesthetic.computer/lib/voice-moods.mjs";

const bucket = "assets-aesthetic-computer";
const cdn = "https://assets.aesthetic.computer";
const storage = new S3Client({ endpoint: "https://" + process.env.ART_ENDPOINT, region: "us-east-1",
  credentials: { accessKeyId: process.env.ART_KEY, secretAccessKey: process.env.ART_SECRET } });
const pending = new Map();
const fail = (statusCode, message) => Object.assign(new Error(message), { statusCode });

export function sampleRequest({ text, mood = "plain", glyph = false, tag = "say" }) {
  if (typeof text !== "string" || !text.trim() || text.length > 1200) throw fail(400, "Speech needs 1–1200 characters.");
  if (typeof mood !== "string" || !Object.hasOwn(voiceMoods, mood)) throw fail(400, "Unknown speech mood.");
  if (typeof tag !== "string" || !/^[a-z][a-z0-9_-]{0,31}$/.test(tag)) throw fail(400, "Invalid speech tag.");
  const spoken = glyph ? glyphName(text) : text.trim().replaceAll("[", "(").replaceAll("]", ")").replace(/\s+/g, " ");
  if (!spoken) throw fail(400, "Use one letter A–Z or digit 0–9.");
  const { cue, stability, style, speed } = voiceMoods[mood];
  const body = { model_id: MODEL, text: cue ? cue + " " + spoken : spoken,
    voice_settings: { stability, style, speed, similarity_boost: 0.9, use_speaker_boost: true } };
  const id = createHash("sha256").update(JSON.stringify([VOICE, body])).digest("hex");
  return { id, body, spoken, mood, tag, voiceId: VOICE, voice: "jeffrey-pvc", provider: "jeffrey", prefix: "tts-cache/jeffrey/" + id };
}

export function chatSampleRequest(speaker, spoken, messageId) {
  if (speaker === "jeffrey") return { ...sampleRequest({ text: spoken, tag: "laklok" }), messageId };
  const voiceId = process.env.PRUTTI_ELEVENLABS_VOICE_ID;
  if (speaker !== "prutti") throw fail(403, "No chat voice for this author.");
  if (!voiceId) throw fail(503, "Pruttivox is unavailable.");
  const text = spoken.replaceAll("[", "(").replaceAll("]", ")");
  const id = createHash("sha256").update(`pruttivox:${voiceId}:${MODEL}:${text}`).digest("hex");
  return { id, spoken: text, mood: "plain", tag: "laklok", voiceId, voice: "prutti-ivc", provider: "pruttivox", messageId,
    prefix: "klokkentales/pruttivox/chat/" + id, body: { text, model_id: MODEL, voice_settings: {
      stability: 0.38, similarity_boost: 0.9, style: 0.48, use_speaker_boost: true, speed: 0.98,
    } } };
}

async function read(key) {
  try {
    const object = await storage.send(new GetObjectCommand({ Bucket: bucket, Key: key }));
    return JSON.parse(await object.Body.transformToString());
  } catch (e) {
    if (e.name === "NoSuchKey" || e.$metadata?.httpStatusCode === 404) return null;
    throw e;
  }
}

async function put(Key, Body, ContentType) {
  await storage.send(new PutObjectCommand({ Bucket: bucket, Key, Body, ContentType,
    ACL: "public-read", CacheControl: "public, max-age=31536000, immutable" }));
}

async function render(db, { id, prefix, body, spoken, mood, voiceId, voice }) {
  const key = prefix + ".json";
  let sample = await read(key);
  if (sample) return sample;
  const leases = db.collection("voice-sample-leases");
  const owner = randomUUID();
  const now = new Date();
  try {
    await leases.updateOne({ _id: id, until: { $lte: now } },
      { $set: { owner, until: new Date(+now + 120000) } }, { upsert: true });
  } catch (e) {
    if (e.code !== 11000) throw e;
    for (let i = 0; i < 20; i++) {
      await delay(500);
      sample = await read(key);
      if (sample) return sample;
    }
    throw fail(503, "Sample is still rendering.");
  }
  try {
    sample = await read(key);
    if (sample) return sample;
    if (!process.env.ELEVENLABS_API_KEY) throw fail(503, "Voice is unavailable.");
    const hour = now.toISOString().slice(0, 13);
    const quota = await db.collection("voice-sample-hours").findOneAndUpdate({ _id: hour },
      { $inc: { attempts: 1 } }, { upsert: true, returnDocument: "after" });
    if ((quota.value ?? quota).attempts > 120) throw fail(429, "Hourly voice render limit reached.");
    const response = await fetch("https://api.elevenlabs.io/v1/text-to-speech/" + voiceId + "/with-timestamps", {
      method: "POST", headers: { "xi-api-key": process.env.ELEVENLABS_API_KEY, "Content-Type": "application/json" },
      body: JSON.stringify(body), signal: AbortSignal.timeout(60000),
    });
    if (!response.ok) throw fail(502, "Voice synthesis failed.");
    const made = await response.json();
    const bytes = Buffer.from(made.audio_base64 || "", "base64");
    if (!bytes.length || !made.alignment?.characters?.length) throw fail(502, "Incomplete speech response.");
    const words = wordTimes(made.alignment, spoken).map(({ s, e }, i) => ({ i, s, e }));
    if (!words.length || words.some(w => !Number.isFinite(w.s) || !Number.isFinite(w.e))) throw fail(502, "Missing word timing.");
    sample = { audio: cdn + "/" + prefix + ".mp3", words, duration: words.at(-1).e, voice, model: MODEL, mood };
    await put(prefix + ".mp3", bytes, "audio/mpeg");
    await put(key, JSON.stringify(sample), "application/json");
    return sample;
  } finally {
    await leases.deleteOne({ _id: id, owner });
  }
}

export async function cachedVoiceSample(db, spec) {
  if (!pending.has(spec.id)) pending.set(spec.id, render(db, spec).finally(() => pending.delete(spec.id)));
  const sample = await pending.get(spec.id);
  // One receipt per sample and caller tag. Cache hits increment the count
  // without duplicating audio, timing data or chat text in this ledger.
  await db.collection("sayings").updateOne({ _id: "voice:" + spec.id + ":" + spec.tag }, {
    $inc: { calls: 1 }, $set: { lastUsed: new Date() },
    $setOnInsert: { provider: spec.provider, voice: sample.voice, model: MODEL, mood: spec.mood, tag: spec.tag,
      ...(spec.messageId ? { messageId: spec.messageId } : {}),
      cacheKey: spec.prefix + ".mp3", url: sample.audio, when: new Date() },
  }, { upsert: true }).catch(() => {});
  return sample;
}
