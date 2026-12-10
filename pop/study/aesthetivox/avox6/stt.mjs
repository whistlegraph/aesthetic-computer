// stt.mjs — ElevenLabs speech-to-text (scribe_v1, character timestamps) on the 11-06 takes, so their syllables come
// from letters, not from guessing by sound. Writes avox6/stt/<LINE>-v<k>.json. No TTS.
//   node avox6/stt.mjs            (run from pop/study/out/pretty-girl-rock)
import { readFileSync, writeFileSync, existsSync } from "node:fs";
import { elevenLabsKey } from "/Users/jas/aesthetic-computer/pop/bin/elevenlabs-key.mjs";
const lines = ["CH1", "CH2", "HOOK", "CH5", "CH6"];
for (const line of lines) for (let v = 0; v < 4; v++) {
  const name = `${line}-v${v}`, out = `avox6/stt/${name}.json`;
  if (existsSync(out)) { console.log(name, "cached"); continue; }
  const form = new FormData();
  form.append("model_id", "scribe_v1");
  form.append("timestamps_granularity", "character");
  form.append("file", new Blob([readFileSync(`sim/takes/${name}.mp3`)], { type: "audio/mpeg" }), `${name}.mp3`);
  const res = await fetch("https://api.elevenlabs.io/v1/speech-to-text", { method: "POST", headers: { "xi-api-key": elevenLabsKey() }, body: form });
  if (!res.ok) { console.error(name, res.status, (await res.text()).slice(0, 300)); process.exit(1); }
  const j = await res.json();
  writeFileSync(out, JSON.stringify(j, null, 1));
  const words = (j.words || []).filter((w) => w.type === "word");
  console.log(name, "ok:", words.length, "words,", (j.words || []).some((w) => w.characters) ? "character timings" : "NO character timings", "lang", j.language_code);
}
