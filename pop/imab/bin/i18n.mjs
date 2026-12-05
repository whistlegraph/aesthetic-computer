#!/usr/bin/env node
// i18n.mjs — jeffrey's own lines in another language, for hitbaker --reveal --lang <code>
// (@jeffrey 2026-12-04: "a danish translated version of this track … the whole thing
// translated … an internationalization path for it").
//
// One file per language in pop/imab/i18n/<code>.json: the lead (one line per phrase of the
// tune, with the English phrase's syllable count), the spoken intro, the stamp, Prutti's
// ad-libs. This renders his parts by jeffrey-pvc (eleven_v4, the voice the screams use):
// each lead phrase said slowly and evenly, one breath, so bin/lingua.py can cut it into its
// syllables and sing them on the tune; the intro said as he says it in the video. Prutti's
// lines go through bin/adlibs.mjs (IMAB_LANG), so they stay in the Pruttivox log.
// Billable, cached by a hash of the request in ~/.cache/ac/imab/i18n/.
//
//   node pop/imab/bin/i18n.mjs da     render the missing takes, print { lead: [paths], intro } as JSON
import { readFileSync, writeFileSync, existsSync, mkdirSync } from "node:fs";
import { createHash } from "node:crypto";
import { resolve } from "node:path";
import { elevenLabsKey } from "../../bin/elevenlabs-key.mjs";

const VOICE = "ZXoQQp5X0PKHGwyZpVIT", MODEL = "eleven_v4";
const lang = process.argv[2];
if (!lang) { console.error("usage: i18n.mjs <lang>"); process.exit(2); }
const L = JSON.parse(readFileSync(resolve(import.meta.dirname, `../i18n/${lang}.json`), "utf8"));
const DIR = resolve(process.env.HOME, ".cache/ac/imab/i18n", lang);
mkdirSync(DIR, { recursive: true });
const SLOW = { stability: 0.6, similarity_boost: 0.9, style: 0.2, use_speaker_boost: true, speed: 0.8 };
const TALK = { stability: 0.4, similarity_boost: 0.9, style: 0.6, use_speaker_boost: true, speed: 1.0 };

const jobs = [
  ...L.lead.map((p, k) => [`lead${k}`, `[singing it slowly, each syllable clear and even] ${p.say ?? p.text}`, SLOW]),
  ["intro", `[casual, friendly, talking to the camera] ${L.intro}`, TALK],
];
let chars = 0;
const out = { lead: [], intro: null };
for (const [id, text, settings] of jobs) {
  const body = { text, model_id: MODEL, voice_settings: settings, language_code: lang };
  const path = resolve(DIR, `${id}-${createHash("sha1").update(JSON.stringify(body)).digest("hex").slice(0, 10)}.mp3`);
  if (id === "intro") out.intro = path; else out.lead.push(path);
  if (existsSync(path)) continue;
  const res = await fetch(`https://api.elevenlabs.io/v1/text-to-speech/${VOICE}?output_format=mp3_44100_128`, {
    method: "POST", headers: { "xi-api-key": elevenLabsKey(), "content-type": "application/json" }, body: JSON.stringify(body) });
  if (!res.ok) { console.error(`REFUSED ${id}: ${res.status} ${(await res.text()).slice(0, 300)}`); process.exit(1); }
  writeFileSync(path, Buffer.from(await res.arrayBuffer()));
  chars += text.length;
  console.error(`rendered ${lang} ${id}: ${text}`);
}
if (chars) console.error(`${chars} characters billed`);
console.log(JSON.stringify(out));
