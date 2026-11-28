#!/usr/bin/env node
// takes.mjs — tombomb's one sung line as whole spoken takes from ElevenLabs (jeffrey-pvc, eleven_v4, with
// timestamps), in several inflections. Same files as pop/aesthetina/bin/phrases.mjs writes, in the same place
// (vault voice/jeffrey-phonemes/phrases/tombomb-quake-<inflection>), so bin/sing.py can stretch them onto the
// hook. Costs a few cents; takes on disk are kept unless --force.
//
//   node pop/tombomb/bin/takes.mjs [--force]
import { readFileSync, writeFileSync, existsSync, mkdirSync } from "node:fs";
import { join, dirname } from "node:path";
import { fileURLToPath } from "node:url";
import { elevenLabsKey } from "../../bin/elevenlabs-key.mjs";

const ROOT = join(dirname(fileURLToPath(import.meta.url)), "..", "..", "..");
const VAULT = process.env.AC_VAULT || join(ROOT, "aesthetic-computer-vault");
const FORCE = process.argv.includes("--force"), KEY = elevenLabsKey();
// the words as they are sung, one to a syllable, and as they are given to the voice
export const SYLLABLES = ["earth", "quake", "dum", "dum", "dum", "do", "do", "do"];
const SPOKEN = "Earth, quake. Dum, dum, dum. Doo, doo, doo";
const FIND = ["earth", "quake", "dum", "dum", "dum", "doo", "doo", "doo"];
// inflections: a v4 audio tag and the end punctuation
export const CADENCES = {
  plain: ["", "."], warm: ["[warmly] ", "."], gentle: ["[gently] ", "."], proud: ["[proudly] ", "."],
  amazed: ["[amazed] ", "!"], loud: ["[loudly, proudly] ", "!"], shout: ["[shouting] ", "!"],
};
const lib = JSON.parse(readFileSync(join(VAULT, "voice", "jeffrey-phonemes", "library.json"), "utf8"));
const dir = join(VAULT, "voice", "jeffrey-phonemes", "phrases");
mkdirSync(dir, { recursive: true });

async function take(cadence) {
  const slug = `tombomb-quake-${cadence}`, meta = join(dir, `${slug}.json`);
  if (!FORCE && existsSync(meta)) return `${slug} (kept)`;
  const [tag, end] = CADENCES[cadence], text = tag + SPOKEN + end;
  let res;
  for (let a = 0; a < 5; a++) {
    res = await fetch(`https://api.elevenlabs.io/v1/text-to-speech/${lib.voice_id}/with-timestamps?output_format=mp3_44100_128`, {
      method: "POST", headers: { "xi-api-key": KEY, "content-type": "application/json" },
      body: JSON.stringify({ text, model_id: "eleven_v4", voice_settings: lib.voice_settings }),
    });
    if (res.ok) break;
    if (res.status !== 429 && res.status < 500) throw new Error(`${slug}: ${res.status} ${await res.text()}`);
    await new Promise((r) => setTimeout(r, 1500 * (a + 1)));
  }
  if (!res.ok) throw new Error(`${slug}: ${res.status}`);
  const j = await res.json(), al = j.alignment, said = al.characters.join("").toLowerCase();
  // each syllable is found in turn in what the voice was timed saying
  const syllables = []; let pos = 0;
  for (const word of FIND) {
    const at = said.indexOf(word, pos);
    if (at < 0) throw new Error(`${slug}: "${word}" not found in the alignment`);
    syllables.push([al.character_start_times_seconds[at], al.character_end_times_seconds[at + word.length - 1]]);
    pos = at + word.length;
  }
  writeFileSync(join(dir, `${slug}.mp3`), Buffer.from(j.audio_base64, "base64"));
  writeFileSync(meta, JSON.stringify({ text, lyric: SYLLABLES.join(" "), cadence, voice: "jeffrey", syllables }, null, 1) + "\n");
  return `${slug} ${syllables.length} syllables · ${syllables.at(-1)[1].toFixed(2)} s · ` + syllables.map(([a, b]) => (b - a).toFixed(2)).join(" ");
}
for (const c of Object.keys(CADENCES)) console.log(await take(c));
