#!/usr/bin/env node
// takes.mjs — imab's syllables as ElevenLabs v4 takes (jeffrey-pvc, eleven_v4, with timestamps), for the
// hitbaker's chorale (@jeffrey 2026-12-01: "doing some eleven labs takes with v4 of the syllables"). The
// voiced syllables the chorale holds (room, i'm, my, ooh), the whole line for the singer, and the label's
// stamp, each said in a few soft inflections,
// written beside the other lanes' takes in the vault (voice/jeffrey-phonemes/phrases/imab-<lyric>-<inflection>)
// with each syllable's start and end. Costs a few cents; takes on disk are kept unless --force.
//
//   node pop/imab/bin/takes.mjs [--force]
import { readFileSync, writeFileSync, existsSync, mkdirSync } from "node:fs";
import { join, dirname } from "node:path";
import { fileURLToPath } from "node:url";
import { elevenLabsKey } from "../../bin/elevenlabs-key.mjs";

const ROOT = join(dirname(fileURLToPath(import.meta.url)), "..", "..", "..");
const VAULT = process.env.AC_VAULT || join(ROOT, "aesthetic-computer-vault");
const FORCE = process.argv.includes("--force"), KEY = elevenLabsKey();
// what the voice is given, and the syllables found in its timing
export const LYRICS = {
  room: { spoken: "Roooom… in my rooooom.", find: ["roo", "my", "roo"] },
  im: { spoken: "I'mmm… I'm a… I'mmm.", find: ["i'm", "i'm", "i'm"] },
  ooh: { spoken: "Ooooh… ooooh… ooooh.", find: ["ooo", "ooo", "ooo"] },
  // the whole line, for the tombomb singer (pop/tombomb/bin/sing.py): one span per sung syllable, found
  // letter for letter (exact: a syllable is not run on into the rest of its word)
  line: { spoken: "I'm a butterfly, flapping for you guys, just a costume, I put on, in my room.", exact: true,
    find: ["i'm", "a", "but", "ter", "fly", "flap", "ping", "for", "you", "guys", "just", "a", "cos", "tume", "i", "put", "on", "in", "my", "room"] },
  // the label's stamp, said
  stamp: { spoken: "Whistlegraph dot org.", exact: true, find: ["whis", "tle", "graph", "dot", "org"], cadences: ["warm", "gentle"] },
};
// inflections: a v4 audio tag; all soft — the chorale wants held vowels, not air or edge
export const CADENCES = { gentle: "[gently, softly] ", warm: "[warmly] ", hum: "[humming softly] ", sing: "[singing softly] " };
const lib = JSON.parse(readFileSync(join(VAULT, "voice", "jeffrey-phonemes", "library.json"), "utf8"));
const dir = join(VAULT, "voice", "jeffrey-phonemes", "phrases");
mkdirSync(dir, { recursive: true });

async function take(lyric, cadence) {
  const slug = `imab-${lyric}-${cadence}`, meta = join(dir, `${slug}.json`), { spoken, find, exact } = LYRICS[lyric];
  if (!FORCE && existsSync(meta)) return `${slug} (kept)`;
  const text = CADENCES[cadence] + spoken;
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
  // each syllable is found in turn after the tag; its end runs to the last letter of the drawn-out run
  const syllables = []; let pos = Math.max(0, said.indexOf("]") + 1);
  for (const word of find) {
    const at = said.indexOf(word, pos);
    if (at < 0) throw new Error(`${slug}: "${word}" not found in the alignment ("${said}")`);
    let end = at + word.length - 1;
    while (!exact && end + 1 < said.length && /[a-z']/.test(said[end + 1])) end++;
    syllables.push([al.character_start_times_seconds[at], al.character_end_times_seconds[end]]);
    pos = end + 1;
  }
  writeFileSync(join(dir, `${slug}.mp3`), Buffer.from(j.audio_base64, "base64"));
  writeFileSync(meta, JSON.stringify({ text, lyric, cadence, voice: "jeffrey", syllables }, null, 1) + "\n");
  return `${slug} ${syllables.length} syllables · ` + syllables.map(([a, b]) => (b - a).toFixed(2)).join(" ");
}
for (const l of Object.keys(LYRICS)) for (const c of LYRICS[l].cadences ?? Object.keys(CADENCES)) console.log(await take(l, c));
