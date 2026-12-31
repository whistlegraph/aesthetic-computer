#!/usr/bin/env node
// tts.mjs — narration.txt → out/narration.mp3 + out/words.json (exact word times).
// Jeffrey PVC through the ElevenLabs timestamp endpoint, same voice and settings
// as marketing/sosoft-reel/tts.mjs. The key comes from the lith vault.
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = dirname(fileURLToPath(import.meta.url));
const OUT = resolve(ROOT, "out");
const text = readFileSync(resolve(ROOT, "narration.txt"), "utf8").trim();
mkdirSync(OUT, { recursive: true });

const vaultPath = resolve(ROOT, "..", "..", "aesthetic-computer-vault", "lith", ".env");
if (!existsSync(vaultPath)) throw new Error(`${vaultPath} is missing`);
const key = readFileSync(vaultPath, "utf8").match(/^ELEVENLABS_API_KEY=['"]?([^'"\r\n]+)/m)?.[1];
if (!key) throw new Error("ELEVENLABS_API_KEY missing from lith vault");

const response = await fetch("https://api.elevenlabs.io/v1/text-to-speech/ZXoQQp5X0PKHGwyZpVIT/with-timestamps", {
  method: "POST",
  headers: { "Content-Type": "application/json", "xi-api-key": key },
  body: JSON.stringify({
    text,
    model_id: "eleven_v4",
    voice_settings: { stability: 0.65, similarity_boost: 0.9, style: 0.15, use_speaker_boost: true, speed: 1.0 },
  }),
});
if (!response.ok) throw new Error(`ElevenLabs ${response.status}: ${await response.text()}`);
const { audio_base64, alignment } = await response.json();
writeFileSync(resolve(OUT, "narration.mp3"), Buffer.from(audio_base64, "base64"));

const words = [];
for (const match of text.matchAll(/\S+/g)) {
  const from = match.index, to = from + match[0].length - 1;
  words.push({
    text: match[0],
    fromMs: Math.round(alignment.character_start_times_seconds[from] * 1000),
    toMs: Math.round(alignment.character_end_times_seconds[to] * 1000),
  });
}
writeFileSync(resolve(OUT, "words.json"), JSON.stringify(words, null, 2) + "\n");
console.log(`wrote narration.mp3 + ${words.length} timed words · ${(words.at(-1).toMs / 1000).toFixed(1)} s`);
