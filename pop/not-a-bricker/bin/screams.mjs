#!/usr/bin/env node
// screams.mjs — "QUICKER!" screamed whole, jeffrey-pvc (eleven_v4), the chaos delivery of
// pop/frothyscreama/bin/scream.mjs (stability 0, style 1, a descriptive tag). One render per
// candidate, kept in ../out/screams/<id>.mp3; a kept file is never rendered again.
//   node pop/not-a-bricker/bin/screams.mjs [--force]
import { readFileSync, writeFileSync, existsSync } from "node:fs";
import { join, dirname } from "node:path";
import { fileURLToPath } from "node:url";
import { elevenLabsKey } from "../../bin/elevenlabs-key.mjs";
const HERE = dirname(fileURLToPath(import.meta.url)), ROOT = join(HERE, "..", "..", "..");
const VAULT = process.env.AC_VAULT || join(ROOT, "aesthetic-computer-vault");
const env = readFileSync(join(VAULT, "lith", ".env"), "utf8");
const KEY = elevenLabsKey();
const VOICE = "ZXoQQp5X0PKHGwyZpVIT", OUT = join(HERE, "..", "out", "screams");
const SETTINGS = { stability: 0, similarity_boost: 0.9, style: 1, use_speaker_boost: true, speed: 1 };
const TAKES = {
  "quicker-a": "[screaming at the top of his lungs] QUICKERRR!",
  "quicker-b": "[throat-shredding hardcore scream] QUICKER! QUIIICKER!",
  "quicker-c": "[frantic, screaming, out of control] QUICKER! QUICKER! QUICKEEER!",
  "bricker-a": "[screaming, losing his mind] NOT A BRICKERRR!",
};
for (const [id, text] of Object.entries(TAKES)) {
  const f = join(OUT, `${id}.mp3`);
  if (existsSync(f) && !process.argv.includes("--force")) { console.log(`${id} (kept)`); continue; }
  const res = await fetch(`https://api.elevenlabs.io/v1/text-to-speech/${VOICE}?output_format=mp3_44100_128`, {
    method: "POST", headers: { "xi-api-key": KEY, "content-type": "application/json" },
    body: JSON.stringify({ text, model_id: "eleven_v4", voice_settings: SETTINGS }) });
  if (!res.ok) throw new Error(`${id}: ${res.status} ${await res.text()}`);
  writeFileSync(f, Buffer.from(await res.arrayBuffer())); console.log(`${id} ← ${text}`);
}
