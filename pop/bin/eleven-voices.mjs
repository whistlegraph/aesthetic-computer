#!/usr/bin/env node
// eleven-voices.mjs — isolate speech from music, then make ElevenLabs
// Instant Voice Clones. One clone per name=clip pair.
//
//   ELEVENLABS_ACCOUNT=fuser node pop/bin/eleven-voices.mjs \
//     "Dalena Tran=~/Desktop/fuser-voices/dalena.wav" \
//     "Hirad Sab=~/Desktop/fuser-voices/hirad.wav" [--no-isolate] [--dry-run]
//
// The isolated clip is kept beside its source as <name>-isolated.mp3.
// Only clone voices whose owners have consented.

import { readFileSync, writeFileSync, existsSync } from "node:fs";
import { homedir } from "node:os";
import { basename, dirname, extname, join } from "node:path";
import { elevenLabsKey, elevenLabsAccount } from "./elevenlabs-key.mjs";

const args = process.argv.slice(2);
const ISOLATE = !args.includes("--no-isolate"), DRY = args.includes("--dry-run");
const pairs = args.filter((a) => a.includes("=")).map((a) => {
  const [name, file] = a.split(/=(.*)/s);
  return { name, file: file.replace(/^~\//, `${homedir()}/`) };
});
if (!pairs.length) { console.error('usage: eleven-voices.mjs "Name=clip.wav" ...'); process.exit(1); }

const KEY = elevenLabsKey();
const API = "https://api.elevenlabs.io/v1";
console.log(`account: ${elevenLabsAccount()}`);

async function call(path, form) {
  const r = await fetch(`${API}${path}`, { method: "POST", headers: { "xi-api-key": KEY }, body: form });
  if (!r.ok) throw new Error(`${path} ${r.status}: ${(await r.text()).slice(0, 300)}`);
  return r;
}

const fileBlob = (path) => new Blob([readFileSync(path)], { type: extname(path) === ".mp3" ? "audio/mpeg" : "audio/wav" });

for (const { name, file } of pairs) {
  if (!existsSync(file)) throw new Error(`missing ${file}`);
  let sample = file;
  if (ISOLATE) {
    sample = join(dirname(file), `${basename(file, extname(file))}-isolated.mp3`);
    if (existsSync(sample)) console.log(`= ${name}: isolated clip already at ${sample}`);
    else if (!DRY) {
      const form = new FormData();
      form.append("audio", fileBlob(file), basename(file));
      const r = await call("/audio-isolation", form);
      writeFileSync(sample, Buffer.from(await r.arrayBuffer()));
      console.log(`✓ ${name}: isolated → ${sample}`);
    }
  }
  if (DRY) { console.log(`(dry) would clone "${name}" from ${sample}`); continue; }
  const form = new FormData();
  form.append("name", name);
  form.append("description", "Instant voice clone, consented; source: Fuser 'Why we built Fuser Apps' (2026-06-25).");
  form.append("files", fileBlob(sample), basename(sample));
  form.append("remove_background_noise", "false");
  const { voice_id } = await (await call("/voices/add", form)).json();
  console.log(`✓ ${name}: voice_id ${voice_id}`);
}
