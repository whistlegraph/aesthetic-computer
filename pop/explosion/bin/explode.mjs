#!/usr/bin/env node
// explode.mjs — set off pop/lib/explosion.mjs and write what is heard.
//
//   node pop/explosion/bin/explode.mjs                       the audition set → out/*.wav and out/explosions.json
//   node pop/explosion/bin/explode.mjs --fire                the fiery set → out/*.wav and out/fires.json
//   node pop/explosion/bin/explode.mjs --chain               chains on a beat → out/*.wav and out/chains.json
//   node pop/explosion/bin/explode.mjs --mic                 the microphone thrown or swaying → out/mics.json
//   node pop/explosion/bin/explode.mjs --check               the blast solve against Kinney & Graham
//   node pop/explosion/bin/explode.mjs --kg 5 --metres 30 --scene yard --name mine
//       also: --fuel KG  --azimuth DEG  --seconds S  --seed N  --overload DB  --wreckage  --play
//
// A WAV is 24-bit stereo at 48 kHz with its peak at −1 dB, as a microphone would have it: nothing under
// 65 Hz, and flattened past 128 dB SPL, which every explosion is. `--air` is the pressure itself with a gain
// ridden up 40 dB after the bang.
import { mkdirSync, writeFileSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { spawnSync } from "node:child_process";
import { explosion, check, burst, SCENES } from "../../lib/explosion.mjs";
import { steamPiston } from "../../lib/steam-piston.mjs";

const OUT = resolve(dirname(fileURLToPath(import.meta.url)), "../out");
const args = process.argv.slice(2), flag = (k) => args.includes(`--${k}`), opt = (k) => { const i = args.indexOf(`--${k}`); return i < 0 ? undefined : args[i + 1]; };
const num = (k) => (opt(k) === undefined ? undefined : Number(opt(k)));

// The audition set: [name, what it is, options]. Each is written twice: whole, and as `<name>-wreckage`,
// the breaking and the collisions alone with the scene's echoes of them (no shock, no fire).
const SET = [
  ["greenhouse", "2 kg beside a glasshouse, heard from 25 m", { kg: 2, metres: 25, scene: "greenhouse" }],
  ["yard", "3 kg in a yard of fences, crates and pots, from 25 m", { kg: 3, metres: 25, scene: "yard" }],
  ["scrapyard", "5 kg in a scrapyard, from 30 m", { kg: 5, metres: 30, scene: "scrapyard" }],
  ["street", "20 kg in a street, from 40 m down it", { kg: 20, metres: 40, scene: "street" }],
  ["street-small", "half a kilo in the same street, from 20 m", { kg: .5, metres: 20, scene: "street" }],
  ["scaffold", "4 kg at the foot of six storeys of scaffolding, from 30 m", { kg: 4, metres: 30, scene: "scaffold" }],
];
// Chains (--chain): one charge among things that are themselves explosive. In the armoury their fuses run out
// on a beat, and every one that goes throws again what the last one landed.
const CHAIN = [
  ["armoury-8s", "an armoury yard cooking off for 8 s, a box every quarter second or so, from 25 m", { kg: 1, metres: 25, scene: "armoury", sceneOptions: { beat: .25, seconds: 8 } }],
  ["armoury-rattle", "the same, twice as fast for 4 s, from 20 m", { kg: .5, metres: 20, scene: "armoury", sceneOptions: { beat: .125, seconds: 4, busy: .7 } }],
  ["armoury-triplets", "in threes for 6 s, from 25 m", { kg: 1, metres: 25, scene: "armoury", sceneOptions: { beat: 1 / 6, seconds: 6, busy: .6 } }],
  ["armoury-slow", "a box every half second for 8 s, from 30 m", { kg: 2, metres: 30, scene: "armoury", sceneOptions: { beat: .5, seconds: 8, busy: .9 } }],
  ["fireworks-stall", "300 g under a fireworks stall: sixty shells set each other off, from 25 m", { kg: .3, metres: 25, scene: "fireworks" }],
];
// The microphone moving (--mic): thrown from inside the blast, or swaying on its stand.
const MIC = [
  ["thrown-greenhouse", "2 kg beside the glasshouse, the microphone 5 m off and thrown", { kg: 2, metres: 5, scene: "greenhouse", micMoves: "thrown" }],
  ["thrown-scrapyard", "3 kg in the scrapyard, the microphone 6 m off and thrown", { kg: 3, metres: 6, scene: "scrapyard", micMoves: "thrown" }],
  ["thrown-armoury", "the armoury going for 6 s, the microphone 6 m off and thrown again and again", { kg: .5, metres: 6, scene: "armoury", sceneOptions: { beat: .25, seconds: 6 }, micMoves: "thrown" }],
  ["sway-street", "20 kg in the street, the microphone 12 m off on a pole that swings", { kg: 20, metres: 12, scene: "street", micMoves: "sway" }],
  ["sway-armoury", "the armoury for 6 s from 8 m, the pole shoved by every box", { kg: 1, metres: 8, scene: "armoury", sceneOptions: { beat: .25, seconds: 6 }, micMoves: "sway" }],
];
// The fiery ones (--fire): a small charge that flings out and lights a lot of petrol. `<name>-flames` is the
// fire alone with the place's echoes of it.
const FIRE = [
  ["petrol-yard", "300 g setting off 20 kg of petrol in the yard, from 25 m", { kg: .3, fuel: 20, metres: 25, scene: "yard" }],
  ["fuel-drums", "half a kilo and 80 kg of fuel in the scrapyard, from 30 m", { kg: .5, fuel: 80, metres: 30, scene: "scrapyard" }],
  ["car-fire", "200 g and a 45 kg tank in the street, from 30 m", { kg: .2, fuel: 45, metres: 30, scene: "street" }],
  ["jerrycan", "100 g and 5 kg of petrol beside the glasshouse, from 15 m", { kg: .1, fuel: 5, metres: 15, scene: "greenhouse" }],
  ["tanker", "2 kg and 600 kg of fuel in the street, from 60 m", { kg: 2, fuel: 600, metres: 60, scene: "street", linger: 6 }],
];

function writeWav(path, L, R, sr, gain) {
  const n = L.length, buf = Buffer.alloc(44 + n * 6);
  buf.write("RIFF", 0); buf.writeUInt32LE(36 + n * 6, 4); buf.write("WAVEfmt ", 8); buf.writeUInt32LE(16, 16); buf.writeUInt16LE(1, 20); buf.writeUInt16LE(2, 22);
  buf.writeUInt32LE(sr, 24); buf.writeUInt32LE(sr * 6, 28); buf.writeUInt16LE(6, 32); buf.writeUInt16LE(24, 34); buf.write("data", 36); buf.writeUInt32LE(n * 6, 40);
  for (let i = 0, o = 44; i < n; i++) for (const x of [L[i], R[i]]) { buf.writeIntLE(Math.max(-8388607, Math.min(8388607, Math.round(x * gain * 8388607))), o, 3); o += 3; }
  writeFileSync(path, buf);
}
// how loud each second is, so a tail can be read without hearing it
const perSecond = (x, sr) => Array.from({ length: Math.ceil(x.length / sr) }, (_, s) => { let e = 0, k = 0; for (let i = s * sr; i < Math.min(x.length, (s + 1) * sr); i++) { e += x[i] * x[i]; k++; } return +(10 * Math.log10(e / k + 1e-12)).toFixed(1); });
function render(name, say, options) {
  const t = Date.now(), e = explosion({ ...(num("overload") === undefined ? {} : { overload: num("overload") }), ...(flag("air") ? { mic: null, overload: 40 } : {}), ...options }), path = resolve(OUT, `${name}.wav`);
  let bad = 0; for (const x of [e.L, e.R]) for (let i = 0; i < x.length; i++) if (!Number.isFinite(x[i])) bad++;
  writeWav(path, e.L, e.R, e.sr, 10 ** (-1 / 20));
  const r = e.report;
  console.log(`${name.padEnd(20)} ${String(r.seconds).padStart(5)} s  shock ${r.shock.peakPa} Pa  ·  ${r.pieces} pieces, ${r.moments.hit ?? 0} collisions, ${r.place.echoes} echoes ringing ${r.place.ringsForS} s  ·  ${say}  [${Date.now() - t} ms]${bad ? `  ✗ ${bad} samples not finite` : ""}`);
  return { name, say, file: path, onsetSample: e.onset, notFinite: bad, dbPerSecond: perSecond(e.mono, e.sr), ...r };
}

mkdirSync(OUT, { recursive: true });
if (flag("piston") || flag("rail") || flag("rocket")) {
  const voice = flag("rail") ? "rail" : flag("rocket") ? "rocket" : "piston";
  const { L, R, sr, openings, room } = steamPiston({ voice, tail: opt("tail"), aftermath: flag("aftermath") || flag("tail"), room: opt("room"), wet: num("wet"), viscosity: num("viscosity"), pressure: num("pressure"), flap: num("flap"), seed: num("seed") });
  const path = resolve(OUT, `${opt("name") ?? (voice === "piston" ? "steam-piston-farter" : voice)}.wav`);
  writeWav(path, L, R, sr, 1);
  console.log(`${path} · ${room} · ${openings} flap openings`);
  if (flag("play")) spawnSync("afplay", [path], { stdio: "inherit" });
} else if (flag("check")) {
  const b = burst();
  console.log(`1 kg of TNT in a ${b.radius * 100} cm sphere: ${b.cells} cells of ${b.dx * 1000} mm, ${b.steps} steps, ${b.seconds * 1e3} ms`);
  console.table(check());
} else if (opt("kg") !== undefined || opt("name")) {
  const options = Object.fromEntries(["kg", "metres", "fuel", "linger", "seconds", "seed"].map((k) => [k, num(k)]).filter(([, v]) => v !== undefined));
  if (opt("azimuth") !== undefined) options.azimuth = num("azimuth") * Math.PI / 180;
  if (opt("scene")) { if (!SCENES[opt("scene")]) { console.error(`--scene: one of ${Object.keys(SCENES).join(", ")}`); process.exit(1); } options.scene = opt("scene"); }
  if (flag("wreckage")) options.mix = { blast: 0, place: 0, fire: 0 };
  const name = opt("name") ?? `explosion-${options.scene ?? "yard"}-${options.kg ?? 5}kg-${options.metres ?? 30}m`, r = render(name, "", options);
  writeFileSync(resolve(OUT, `${name}.json`), JSON.stringify(r, null, 1));
  console.log(JSON.stringify(r, null, 1));
  if (flag("play")) spawnSync("afplay", [r.file], { stdio: "inherit" });
} else if (flag("chain") || flag("mic")) {
  const all = (flag("chain") ? CHAIN : MIC).map(([name, say, options]) => render(name, say, options));
  writeFileSync(resolve(OUT, flag("chain") ? "chains.json" : "mics.json"), JSON.stringify({ explosions: all }, null, 1));
  for (const e of all) console.log(`${e.name}: ${e.blasts} blasts at ${e.blastsAtS.slice(0, 24).join(" ")}${e.blasts > 24 ? " …" : ""} · thrown again ${e.thrownAgain} · microphone ${e.microphone}${e.microphoneEndsM ? " ends " + e.microphoneEndsM.join(", ") + " m away" : ""}`);
} else if (flag("fire")) {
  const all = FIRE.flatMap(([name, say, options]) => [render(name, say, options), render(`${name}-flames`, `${say}: the fire alone`, { ...options, mix: { blast: 0, place: 0, smash: 0, wreck: 0 } })]);
  writeFileSync(resolve(OUT, "fires.json"), JSON.stringify({ explosions: all }, null, 1));
  console.log(`→ ${OUT}`);
} else {
  const all = SET.flatMap(([name, say, options]) => [render(name, say, options), render(`${name}-wreckage`, `${say}: the wreckage alone`, { ...options, mix: { blast: 0, place: 0, fire: 0 } })]);
  writeFileSync(resolve(OUT, "explosions.json"), JSON.stringify({ solve: check(), explosions: all }, null, 1));
  console.log(`→ ${OUT}`);
}
