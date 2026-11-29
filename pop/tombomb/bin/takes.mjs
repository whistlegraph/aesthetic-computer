#!/usr/bin/env node
// takes.mjs — tombomb's words as whole spoken takes from ElevenLabs (jeffrey-pvc, eleven_v4, with
// timestamps), in several inflections. Four lyrics of two words: earth quake (with its dums and doos), rom
// com, home lone, head ache (@jeffrey 2026-11-28), each also screamed. Same files as pop/aesthetina/bin/phrases.mjs writes, in the same place
// (vault voice/jeffrey-phonemes/phrases/tombomb-<lyric>-<inflection>), so bin/sing.py can stretch them onto the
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
export const LYRICS = {
  quake: { syllables: ["earth", "quake", "dum", "dum", "dum", "do", "do", "do"], spoken: "Earth, quake. Dum, dum, dum. Doo, doo, doo", find: ["earth", "quake", "dum", "dum", "dum", "doo", "doo", "doo"] },
  romcom: { syllables: ["rom", "com"], spoken: "Rom, com", find: ["rom", "com"] },
  homelone: { syllables: ["home", "lone"], spoken: "Home, lone", find: ["home", "lone"] },
  headache: { syllables: ["head", "ache"], spoken: "Head, ache", find: ["head", "ache"] },
};
export const SYLLABLES = LYRICS.quake.syllables;
// inflections: a v4 audio tag and the end punctuation
export const CADENCES = {
  plain: ["", "."], warm: ["[warmly] ", "."], gentle: ["[gently] ", "."], proud: ["[proudly] ", "."],
  amazed: ["[amazed] ", "!"], loud: ["[loudly, proudly] ", "!"], shout: ["[shouting] ", "!"],
  scream: ["[screaming] ", "!!"],
};
// a scream is given the settings frothyscreama's screams have
const SCREAM = { stability: .5, similarity_boost: .9, style: .6, use_speaker_boost: true, speed: 1 };
const lib = JSON.parse(readFileSync(join(VAULT, "voice", "jeffrey-phonemes", "library.json"), "utf8"));
const dir = join(VAULT, "voice", "jeffrey-phonemes", "phrases");
mkdirSync(dir, { recursive: true });

async function take(lyric, cadence) {
  const slug = `tombomb-${lyric}-${cadence}`, meta = join(dir, `${slug}.json`), { syllables: SYLLABLES, spoken: SPOKEN, find: FIND } = LYRICS[lyric];
  if (!FORCE && existsSync(meta)) return `${slug} (kept)`;
  const [tag, end] = CADENCES[cadence], text = tag + SPOKEN + end;
  let res;
  for (let a = 0; a < 5; a++) {
    res = await fetch(`https://api.elevenlabs.io/v1/text-to-speech/${lib.voice_id}/with-timestamps?output_format=mp3_44100_128`, {
      method: "POST", headers: { "xi-api-key": KEY, "content-type": "application/json" },
      body: JSON.stringify({ text, model_id: "eleven_v4", voice_settings: cadence === "scream" ? SCREAM : lib.voice_settings }),
    });
    if (res.ok) break;
    if (res.status !== 429 && res.status < 500) throw new Error(`${slug}: ${res.status} ${await res.text()}`);
    await new Promise((r) => setTimeout(r, 1500 * (a + 1)));
  }
  if (!res.ok) throw new Error(`${slug}: ${res.status}`);
  const j = await res.json(), al = j.alignment, said = al.characters.join("").toLowerCase();
  // each syllable is found in turn in what the voice was timed saying, after the tag
  const syllables = []; let pos = Math.max(0, said.indexOf("]"));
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
for (const l of Object.keys(LYRICS)) for (const c of Object.keys(CADENCES)) console.log(await take(l, c));
