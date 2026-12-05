#!/usr/bin/env node
// screams.mjs — the imab hook screamed, for hitbaker --reveal's climb (@jeffrey
// 2026-12-04: "i like the frothyscreama vocals we have … work our way up to those
// extreme processed scream versions in the track, then tone it back down to bedroom
// and hammer piano by the end"). The frothyscreama recipe: jeffrey-pvc (eleven_v4),
// one line = one render, a whole line in one breath. Two deliveries per line:
//   plain — "[screaming] …!" at frothyscreama's scream settings (chorus 2's shadow)
//   wild  — the chaos delivery, stability 0 / style 1 (the finale)
// Billable, cached by a hash of text + settings in ~/.cache/ac/imab/screams/.
//
//   node pop/imab/bin/screams.mjs          render the missing takes, print the paths as JSON
import { writeFileSync, existsSync, mkdirSync } from "node:fs";
import { createHash } from "node:crypto";
import { resolve } from "node:path";
import { elevenLabsKey } from "../../bin/elevenlabs-key.mjs";
import { SETTINGS, WILD_SETTINGS } from "../../frothyscreama/bin/scream.mjs";

const VOICE = "ZXoQQp5X0PKHGwyZpVIT", MODEL = "eleven_v4";
const DIR = resolve(process.env.HOME, ".cache/ac/imab/screams");
mkdirSync(DIR, { recursive: true });

// [id, plain text, wild tag, wild text] — the hook, line by line, as sung in each pass
export const LINES = [
  ["l1", "I'M A BUTTERFLYYY", "[throat-shredding hardcore scream] {text}", "I'M A! BUTTERFLYYYYY!"],
  ["l2", "FLAPPING FOR YOU GUYS", "[screaming, losing his mind] {text}", "FLAPPING! FOR YOU! GUUUUYS!"],
  ["l3", "JUST A COSTUUUME", "[voice cracking, screaming] {text}", "JUST A! COSTUUUUME!"],
  ["l4", "I PUT ON", "[frantic, screaming, out of control] {text}", "I PUT! ONNNN!"],
  ["l5", "IN MY ROOOOM", "[screaming until his voice gives out] {text}", "IN MY! ROOOOOOOM!"],
];

const bodyOf = (text, tag, settings) => ({ text: tag.replace("{text}", text), model_id: MODEL, voice_settings: settings });
const pathOf = (id, kind, body) => resolve(DIR, `${id}-${kind}-${createHash("sha1").update(JSON.stringify(body)).digest("hex").slice(0, 10)}.mp3`);

// single shouts placed by hand (@jeffrey 2026-12-04: "a scream take around 0:55 … so it
// sounds very extreme, like jeffrey is being zapped back alive")
const IDLE = { stability: 0.4, similarity_boost: 0.85, style: 0.45, use_speaker_boost: true, speed: 0.9 };
export const SHOUTS = { zap: { text: "[jolted awake by electricity, screaming at the top of his lungs] AAAAAAAAAHHHHHH!!", model_id: MODEL, voice_settings: WILD_SETTINGS },
  // the robot is there in the intro (@jeffrey 2026-12-04: "ums or uhs … to show that jeffrey
  // is there … like a bit of the robot … before jeffrey starts / prutti says now")
  hmm: { text: "[idly thinking to himself, quiet] hmmm...", model_id: MODEL, voice_settings: IDLE },
  uh: { text: "[distracted, waking up] uhhh...", model_id: MODEL, voice_settings: IDLE },
  um: { text: "[hesitant, thinking] ummm...",   /* no "okay" (@jeffrey 2026-12-04: "i dont like the okay") */ model_id: MODEL, voice_settings: IDLE } };
export const shoutPath = (id) => pathOf(id, "shout", SHOUTS[id]);

export function takes() {
  return LINES.map(([id, plain, wildTag, wildText]) => {
    const p = bodyOf(plain, "[screaming] {text}!", SETTINGS.scream), w = bodyOf(wildText, wildTag, WILD_SETTINGS);
    return { id, plain: { body: p, path: pathOf(id, "plain", p) }, wild: { body: w, path: pathOf(id, "wild", w) } };
  });
}

if (import.meta.url === `file://${process.argv[1]}`) {
  let chars = 0, made = 0;
  for (const t of takes()) for (const kind of ["plain", "wild"]) {
    const { body, path } = t[kind];
    if (existsSync(path)) continue;
    const res = await fetch(`https://api.elevenlabs.io/v1/text-to-speech/${VOICE}?output_format=mp3_44100_128`, {
      method: "POST", headers: { "xi-api-key": elevenLabsKey(), "content-type": "application/json" }, body: JSON.stringify(body) });
    if (!res.ok) { console.error(`REFUSED ${t.id} ${kind}: ${res.status} ${(await res.text()).slice(0, 300)}`); process.exit(1); }
    writeFileSync(path, Buffer.from(await res.arrayBuffer()));
    chars += body.text.length; made++;
    console.error(`rendered ${t.id} ${kind}: ${body.text}`);
  }
  for (const id of Object.keys(SHOUTS)) {
    const body = SHOUTS[id], path = shoutPath(id);
    if (existsSync(path)) continue;
    const res = await fetch(`https://api.elevenlabs.io/v1/text-to-speech/${VOICE}?output_format=mp3_44100_128`, {
      method: "POST", headers: { "xi-api-key": elevenLabsKey(), "content-type": "application/json" }, body: JSON.stringify(body) });
    if (!res.ok) { console.error(`REFUSED ${id}: ${res.status} ${(await res.text()).slice(0, 300)}`); process.exit(1); }
    writeFileSync(path, Buffer.from(await res.arrayBuffer()));
    chars += body.text.length; made++;
    console.error(`rendered shout ${id}: ${body.text}`);
  }
  console.error(`${made} takes, ${chars} characters billed`);
  console.log(JSON.stringify(takes().map((t) => ({ id: t.id, plain: t.plain.path, wild: t.wild.path }))));
}
