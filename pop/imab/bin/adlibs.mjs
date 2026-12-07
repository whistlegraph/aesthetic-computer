#!/usr/bin/env node
// adlibs.mjs — two friends on a call between his first and second pass (@jeffrey
// 2026-12-04: "ad libs 'is he gonna do it again?' 'yes i think so!' like by ditzy
// girls via eleven labs … put them between first and second voice … like they are on
// a phone or skype call … harmonizing, side kicked, counterpointed with the piano").
// ElevenLabs library voices (eleven_v4): Laura (young, quirky) asks, Jessica (young,
// playful) answers, and Laura says the answer too so the two can sing it in thirds.
// Billable, cached by a hash of text + settings in ~/.cache/ac/imab/adlibs/.
//
//   node pop/imab/bin/adlibs.mjs     render the missing takes, print { id: path } as JSON
import { writeFileSync, existsSync, mkdirSync, appendFileSync, readFileSync } from "node:fs";
import { createHash } from "node:crypto";
import { resolve } from "node:path";
import { elevenLabsKey } from "../../bin/elevenlabs-key.mjs";
import { klokkentalesVault, loadKlokkentalesEnv } from "../../../marketing/klokkentales/lib/env.mjs";

// PRUTTIVOX: the consented Prutti IVC (@jeffrey 2026-12-04: "its okay with prutti!").
// He is the friend who asks, and the one who wants to learn it at the end. Same lane rules
// as klokkentales: every render logged to the vault Pruttivox log, never an endorsement
// (the whistlegraph stamp stays Kitty), and the release credits say it is a synthetic voice.
const receipt = resolve(klokkentalesVault, "voices", "prutti", "voice.json");
const PRUTTI = loadKlokkentalesEnv().PRUTTI_ELEVENLABS_VOICE_ID
  || (existsSync(receipt) ? JSON.parse(readFileSync(receipt, "utf8")).voiceId : null);
if (!PRUTTI) throw new Error("no Prutti voice id (vault klokkentales PRUTTI_ELEVENLABS_VOICE_ID)");
const pruttiLog = resolve(klokkentalesVault, "pruttivox", "log.jsonl");

const DIR = resolve(process.env.HOME, ".cache/ac/imab/adlibs");
mkdirSync(DIR, { recursive: true });
const KITTY = "oqZQnEg1WK3eXtOOW4x8";   // library: "Kitty - Sweet, Sultry & Playful" — the stamp
const LAURA = "FGY2WhTYpPnrIDTdsKH5", JESSICA = "cgSgspJ2msm6clMCkdW9", WILL = "bIHbv24MWmeRgasZH58o", MODEL = "eleven_v4";
// The giggly takes (@jeffrey 2026-12-04 kept these over a calmer re-take), sung through
// aesthetivox on a light VoIP line; the answer is two different people, a girl and a boy
const SETTINGS = { stability: 0.35, similarity_boost: 0.8, style: 0.7, use_speaker_boost: true, speed: 1 };

// confused, wondering (@jeffrey 2026-12-04: "ummm, is he, like gonna do it, again!?" /
// "yes! i ... errrm think... so....?")
// Each one asked for a different amount of expression ("different levels of expression"):
// Laura all over the place, Jessica in between, Will nearly deadpan under her
const WILD = { stability: 0.2, similarity_boost: 0.8, style: 0.95, use_speaker_boost: true, speed: 0.92 };
const MID = { stability: 0.45, similarity_boost: 0.8, style: 0.5, use_speaker_boost: true, speed: 0.95 };
const FLAT = { stability: 0.75, similarity_boost: 0.8, style: 0.1, use_speaker_boost: true, speed: 0.95 };
export const ADLIBS = [
  // the audio stamp, tucked into the mix (@jeffrey: "a whistlegraph dot org audio stamp
  // from a 'cute sexy girl'")
  ["stamp", KITTY, "[whispering, playful, a little smile] whistlegraph dot org", { stability: 0.4, similarity_boost: 0.8, style: 0.6, use_speaker_boost: true, speed: 0.9 }],
  // before the finale's drop (@jeffrey 2026-12-04: "1:17 or so before that drop prutti
  // should be like 'and around and around we go!'")
  // as the butters go round (@jeffrey 2026-12-04: "so it's like jeffrey is some kind of
  // imab machine … when butter butter happens, before the around and around we go, prutti
  // can say 'oh boy, i'm revving it more!'")
  // (@jeffrey 2026-12-06: "instead of revving it more say TWO MORE TIMES!", then "maybe he
  // should say 'im executing it two more times!'" — the finale and the room choir are the two)
  ["rev", PRUTTI, "[delighted, cranking a lever] oh boy... i'm executing it TWO MORE TIMES!", { ...WILD, similarity_boost: 0.9 }],
  // around 1:30, as the power chords hit (@jeffrey 2026-12-04)
  ["planet", PRUTTI, "[ecstatic, over the noise] we got the whole planetary whistlegraph graphing now! keep whistlegraphing!", { ...WILD, similarity_boost: 0.9 }],
  // as the room choir comes in (@jeffrey 2026-12-04: "prutti at 1:33 can say 'keep looping
  // it, keep it on the loop now!'")
  ["loop", PRUTTI, "[hyped, egging him on] keep looping it! keep it on the loop now!", { ...WILD, similarity_boost: 0.9 }],
  // into the last pass (@jeffrey 2026-12-05: "maybe before the very last one prutti can be
  // saying 'go go go!'")
  ["go", PRUTTI, "[shouting, urging him on, fast and breathless] go! go! go!", { ...WILD, similarity_boost: 0.9 }],
  ["around", PRUTTI, "[gleeful, building up] and around... and around... we go!", { ...WILD, similarity_boost: 0.9 }],
  // THE CALL AND RESPONSE, as @jeffrey wrote it (2026-12-04): "'is he like gonna do it
  // again?' 'umm, yes i think, he is starting right now!'" — the answer is pitched an
  // octave under the question in the mix, so he answers himself
  // (then: "can the goodiepal / prutti narrative be more like 'is it going to start again?'
  // 'yes yes, i'm fixing it now, here we go!'")
  // the machine fizzles out on the first "room" (@jeffrey 2026-12-04: "the first 'room' can
  // glitch / fizzle out, so prutti can squeal or scream, and then ask if it will start again")
  // the other character is his little girl (@jeffrey 2026-12-04: "it would be his little girl
  // but we dont have to name names … his daughter"): Laura's delivery, made a child in
  // hitbaker (child: true — up ~4 semitones, formants and all); unnamed, and no "papa"
  ["squeal", LAURA, "[a little girl squealing in alarm] eeeeeek!! oh no no no!", WILD],
  // he presses the button as "steps" glitches out (@jeffrey 2026-12-04: "when steps is
  // glitching out prutti should say now! so it's like he beeped it")
  ["now", PRUTTI, "[pressing the big button, triumphant] NOW!", { ...WILD, similarity_boost: 0.9 }],
  // she asks him by name (@jeffrey 2026-12-05: "can we add prutti's name... 'is it going to
  // start again prutti?'")
  ["askF", LAURA, "[a little girl, curious, a little impatient] is it going to start again, Prutti?", WILD],
  ["yesF", PRUTTI, "[busy, tinkering, then triumphant] yes, yes... i'm fixing it now... here we go!", { ...MID, similarity_boost: 0.9 }],
  // THE PROJECTOR (@jeffrey 2026-12-04: "maybe prutti can mention he found the ancient
  // whistlegraph tutorial projector … and the other character can be a girl"; then: "he found
  // the IMAB tutorial tape"): the intro
  ["found", PRUTTI, "[excited, hushed, like he dug up treasure] look what i found... it's an old whistlegraph eye-mab tape... and graphic score!", { ...MID, similarity_boost: 0.9 }],
  ["works", LAURA, "[a little girl, amazed, a little doubtful] whoaaa... does it still work?", MID],
  // "around and around we go" sung by both of them (@jeffrey 2026-12-04)
  ["aroundK", LAURA, "[a little girl, singing along gleefully] and around... and around... we go!", WILD],
  ["bootF", PRUTTI, "[eager, rubbing his hands together] let's boot it up!", { ...MID, similarity_boost: 0.9 }],
  // he wakes back up (@jeffrey 2026-12-04: "put the hey guys after the 'fixing it now' … so
  // its like he is waking up again … glitching then starting … and prutti can say 'tak
  // smukke blomst!'"): Danish in every language
  ["takF", PRUTTI, "[warm, delighted, a little teasing] tak, smukke blomst!", { ...MID, similarity_boost: 0.9 }],
  // …and she has the last word (@jeffrey 2026-12-04: "in the end she says 'ya!' and laughs")
  // she cheers him back in (@jeffrey 2026-12-06: "can she say 'Yaaaaa!' … right before
  // jeffrey starts again the 'i'm'")
  ["yaaa", LAURA, "[a little girl, cheering, thrilled] yaaaaaa!", WILD],
  ["yaK", LAURA, "[a little girl, delighted] ya! [giggles happily]", WILD],
  ["end", PRUTTI, "[amazed, then decided] wow... i really gotta learn that one.", { ...MID, similarity_boost: 0.9 }],
]

// INTERNATIONAL (@jeffrey 2026-12-04: "a danish translated version … an internationalization
// path"): IMAB_LANG=da reads i18n/da.json and says each line in that language, the
// delivery tag in brackets kept in English (ElevenLabs reads it as direction, not words)
const LANG = process.env.IMAB_LANG;
if (LANG) {
  const L = JSON.parse(readFileSync(resolve(import.meta.dirname, `../i18n/${LANG}.json`), "utf8"));
  for (const row of ADLIBS) {
    const said = row[0] === "stamp" ? L.stamp : L.adlibs?.[row[0]];
    if (said) row[2] = (row[2].match(/^\[[^\]]*\]\s*/)?.[0] ?? "") + said;
    row.push(LANG);
  }
}

const pathOf = (id, body, voice) => resolve(DIR, `${id}-${createHash("sha1").update(JSON.stringify([voice, body])).digest("hex").slice(0, 10)}.mp3`);

if (import.meta.url === `file://${process.argv[1]}`) {
  const out = {};
  let chars = 0;
  for (const [id, voice, text, settings = SETTINGS, lang] of ADLIBS) {
    const body = { text, model_id: MODEL, voice_settings: settings, ...(lang ? { language_code: lang } : {}) }, path = pathOf(id, body, voice);
    out[id] = path;
    if (existsSync(path)) continue;
    const res = await fetch(`https://api.elevenlabs.io/v1/text-to-speech/${voice}?output_format=mp3_44100_128`, {
      method: "POST", headers: { "xi-api-key": elevenLabsKey(), "content-type": "application/json" }, body: JSON.stringify(body) });
    if (!res.ok) { console.error(`REFUSED ${id}: ${res.status} ${(await res.text()).slice(0, 300)}`); process.exit(1); }
    writeFileSync(path, Buffer.from(await res.arrayBuffer()));
    chars += text.length;
    if (voice === PRUTTI) appendFileSync(pruttiLog, JSON.stringify({ slug: `imab-${id}`, text, from: "@jeffrey", published: false, use: `imab single ad-lib${LANG ? ` (${LANG})` : ""} (Prutti OK'd 2026-12-04)`, at: new Date().toISOString() }) + "\n");
    console.error(`rendered ${id}: ${text}`);
  }
  if (chars) console.error(`${chars} characters billed`);
  console.log(JSON.stringify(out));
}
