// Record the voices of a toon.
//
//   node toons/takes.mjs episode            what is recorded and what is missing
//   node toons/takes.mjs episode --take     record the missing lines (paid: ElevenLabs)
//   node toons/takes.mjs episode --take a b record only lines a and b
//
// An episode exports `script`: [{ name, who, voice, text, says, speed }]. A take
// is kept with its letter timings in toons/out/takes/<code>/<name>.json and is
// never recorded over: move the old one aside to recast a line.
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";
import { clip, folder, rate, request, stamp } from "./voices.mjs";

const [episode, ...rest] = process.argv.slice(2);
if (!episode) throw Error("node toons/voices.mjs episode [--take [names]]");
const { script, toon } = await import(pathToFileURL(resolve("toons/episodes", episode + ".mjs")));
const code = toon.manifest.code, take = rest.includes("--take"), only = rest.filter(r => !r.startsWith("--"));
mkdirSync(folder(code), { recursive: true });
let letters = 0;
for (const line of script) {
  if (line.from) { console.log(line.name.padEnd(12), "from", line.from, "at speed", line.speed ?? 1); continue; }
  const file = new URL(line.name + ".json", folder(code)), key = stamp(line);
  const kept = existsSync(file) && JSON.parse(readFileSync(file, "utf8"));
  if (kept && kept.key !== key) console.log(line.name.padEnd(12), "recorded from an older script: move it aside to recast");
  else if (kept) console.log(line.name.padEnd(12), (clip(code, line).pcm.length / rate).toFixed(2) + " s", line.text);
  else if (!take || only.length && !only.includes(line.name)) {
    letters += line.text.length;
    console.log(line.name.padEnd(12), "missing", line.text);
  } else {
    const { elevenLabsKey } = await import("../pop/bin/elevenlabs-key.mjs");
    const response = await fetch(`https://api.elevenlabs.io/v1/text-to-speech/${line.voice}/with-timestamps?output_format=pcm_24000`, {
      method: "POST", headers: { "xi-api-key": elevenLabsKey("ac"), "content-type": "application/json" },
      body: request(line), signal: AbortSignal.timeout(60000),
    });
    if (!response.ok) {
      const { detail } = await response.json().catch(() => ({}));
      throw Error(line.name + " · " + response.status + " · " + (detail?.status || detail?.message || "speech request failed"));
    }
    const { alignment, audio_base64 } = await response.json();
    const bytes = Buffer.from(audio_base64, "base64");
    if (!alignment?.characters?.length || bytes.length < 2400 || bytes.length % 2) throw Error("Incomplete recording for " + line.name);
    writeFileSync(file, JSON.stringify({ key, voice: line.voice, text: line.text, rate, alignment, pcm: audio_base64 }), { flag: "wx" });
    console.log(line.name.padEnd(12), (clip(code, line).pcm.length / rate).toFixed(2) + " s", "recorded", line.text);
  }
}
if (letters) console.log(letters, "characters still to record. Add --take to record them.");
