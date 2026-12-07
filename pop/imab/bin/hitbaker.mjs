#!/usr/bin/env node
// hitbaker.mjs — the imab CHART arrangement, calibrated by pop/study.
//
// The single-study chart pass (papers/study-one-step, "This week's
// chart") found five production invariants across the Hot 100 top ten
// and this bake aims at all of them, on the same 124 grid and in the
// same key the takes are sung in:
//
//   LUFS  −8.5      (chart −6.7..−8.9; floor demo1 was −11.7)
//   LRA   ≤ 6       (chart 2.6–6.6 — a wall, not a mountain range)
//   perc  ~0.2      (backbeat every 2 & 4, heavier hats; floor was 0.06)
//   mid   within 7dB (chord stabs + chant keep 1–4k lit under the voice)
//   width 0.7–0.87  (hats/stabs/shaker staged wide; kick/sub/bass/vox mono)
//
// One Step's arrangement lessons ride along: near-full arrival by bar 4,
// a 4-bar break by subtraction on the DOMINANT (G pedal — the hook cycle
// hands it to us), new material in the finale, and the finale is the
// loudest sustained passage (terminal lift).
//
// Form (104 bars ≈ 3:21 + tail):
//   0 intro · 4 VERSE1 · 20 pre · 24 CHORUS1 · 40 verse2 · 52 pre
//   56 CHORUS2 · 72 BREAK (G, kickless) · 76 FINALE (24, loudest)
//   100 peel · 104 last hit
//
// Vocals: chorus doors at 24 / 56 / 76. If the sacred phrase exists it
// is placed there untouched (demo6 gain law); vocal-sets.json addresses
// still resolve (A = bar 24 here). Without a vocal the bake renders as
// the instrumental bed the takes will drop into.
//
//   node pop/imab/bin/hitbaker.mjs --story  # original Whistlegraph unison, verse/chorus edit
//   node pop/imab/bin/hitbaker.mjs
//   → out/imab-hitbaker-demo1.wav + .mp3   (then verify:
//     pop/.venv/bin/python pop/study/study.py out/imab-hitbaker-demo1.wav ...)

import { readFileSync, writeFileSync, existsSync, mkdirSync, readdirSync, statSync, renameSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import { mixEventMarimba } from "../../marimba/synths/marimba.mjs";
import { applyWobble } from "../../dance/synths/fx.mjs";
import { rubikBar, arc, describeBar } from "./rubik.mjs";
import { weeplace } from "./weeplace.mjs";
import { dyn } from "./dynamics.mjs";
import { clap, handsAt } from "./clapsim.mjs";

const HERE = dirname(fileURLToPath(import.meta.url));
const REPO = resolve(HERE, "../../..");
const OUT = resolve(HERE, "../out");
const KIT = resolve(HERE, "../samples/kit");
// --story uses the original Whistlegraph performance as one unison choir.
// --pocket plays the same vocal and form with a smaller rhythm section.
// --prism plays the pocket edit with plucked contrabass and a resampled piano hook.
// --closure-gate is the word comp with the carrier and choir doubles gated off
// around each stop consonant, so only the lead sounds the closure and burst.
// --closure-air adds the gate and lets the lead's unvoiced consonants keep
// their full top end (the >5.2 kHz shelf still applies to vowels).
// --reveal (@jeffrey 2026-12-03: "longer parts, more reveal, better instrumental
// stuff") is the gated word comp over the whole 98-bar record, unedited. He sings
// six complete passes (verse 1, chorus 1 twice, chorus 2, the finale twice); the
// way in, the pre-choruses, verse 2, the counter-subject and the break are the
// band's, and the subject is handed round in them so the hook never stops.
const REVEAL = process.argv.includes("--reveal");
const CLOSURE_AIR = process.argv.includes("--closure-air");
const CLOSURE_GATE = REVEAL || CLOSURE_AIR || process.argv.includes("--closure-gate");
const WORD_COMP = CLOSURE_GATE || process.argv.includes("--word-comp");
const PAIRED = WORD_COMP || process.argv.includes("--paired");
const CLASSIC_TONE = PAIRED || process.argv.includes("--oldvox-tone");
const CLEAN = CLASSIC_TONE || process.argv.includes("--tone-clean");
const TONE = CLEAN || process.argv.includes("--tone");
const FLOW = TONE || process.argv.includes("--flow");
const LOOP = FLOW || process.argv.includes("--loop");
const PRISM = LOOP || process.argv.includes("--prism");
const POCKET = PRISM || process.argv.includes("--pocket");
const STORY = POCKET || process.argv.includes("--story");
const WORK = process.env.IMAB_WORK ? resolve(process.env.IMAB_WORK) : resolve(process.env.HOME, ".cache/ac/imab", CLOSURE_AIR ? "word-comp-air" : REVEAL ? "reveal" : CLOSURE_GATE ? "word-comp-gate" : WORD_COMP ? "word-comp" : PAIRED ? "paired" : CLASSIC_TONE ? "oldvox-tone" : CLEAN ? "tone-clean" : TONE ? "tone" : FLOW ? "flow" : LOOP ? "loop" : PRISM ? "prism" : POCKET ? "pocket" : STORY ? "story" : ".");
mkdirSync(WORK, { recursive: true });
const sh = (cmd, args, opts = {}) => spawnSync(cmd, args, { stdio: ["ignore", "ignore", "inherit"], ...opts });

const SR = 48_000, BPM = 124, BEAT = 60 / BPM, BAR = 4 * BEAT;
// --lean: the staged, conservative variant (2026-11-20). Same grid, harmony
// and word score; bars 0–8 become an instrumental way in, layers enter in
// stages, verse 2 drops back, the choir is lead-only, and the record ends
// on a short xylophone cadence at bar 98. Every difference is gated on LEAN;
// without the flag this file bakes imab-hitbaker-demo1 exactly as before.
// --plain: the lean orchestration with the poem sung straight (2026-11-21).
// One smooth half-time voice says the whole lyric from bar 0 and again at
// 16 / 32 / 48 / 76; no word score, no group, no shimmer.
const PLAIN = process.argv.includes("--plain");
// --oldvox: the lean band under the September vocal arrangement (2026-11-23) —
// vocal-score.json word events, harmonies, other-take call-and-response,
// lead + group at every chorus door, the old choir and holyvox. Every vocal
// gate below reads VLEAN, so only the band is lean.
// --bach: the oldvox record (2026-12-01) with a cuter way in, more angels,
// and Bach's differences between the sections — the hook as a music-box
// subject answered in canon, verse 2 reharmonised over a walking bass, a
// counter-subject under chorus 2, the subject inverted in the break, a
// stretto finale and a suspended cadence.
const BACH = STORY || process.argv.includes("--bach");
const OLDVOX = BACH || process.argv.includes("--oldvox");
const LEAN = PLAIN || OLDVOX || process.argv.includes("--lean");
const VLEAN = LEAN && !OLDVOX;
// The C engine (pop/imab/c/hitbaker) renders by default: this file writes
// the score and the engine plays it. --js mixes here instead, as before,
// so the two renders can be compared.
const JS = process.argv.includes("--js");
// --release: the release arrangement of --bach (@jeffrey 2026-12-01: "shorten the whole narrative … a real
// release arrangement … more of a buildup and arc"). The record is rendered whole and the C engine joins
// these bar ranges: the way in, verse 1 cut to eight bars, pre 1, chorus 1 whole, verse 2 cut to eight,
// pre 2, chorus 2 whole, the break, the finale cut to sixteen (its entry and its cadence), the close.
// 86 of 98 bars. Every sung phrase keeps its end
const RELEASE = STORY || (BACH && process.argv.includes("--release"));
// --two: the two-minute edit (@jeffrey: "maybe a 2 min version would be better to hold") — the way in (one bar
// long, so his first "room" finishes), pre 1 from its second bar, chorus 1, verse 2 cut to four, pre 2,
// the break, the finale's entry and its cadence. 62 bars; chorus 2 goes (the finale restates the hook)
const TWO = RELEASE && process.argv.includes("--two");
// Keep four bars of music box, eight bars per verse, a turnaround after
// each hook, then the drumless bridge and the final cadence.
const STORY_BARS = [[0, 4], [8, 16], [20, 36], [40, 48], [52, 68], [72, 86], [94, 98]];
// Each entry keeps eight bars of the band and exactly one complete performance.
// --reveal: the take's breath (its first 0.06 s) sits ahead of the bar and "i'm" starts
// sounding on the downbeat, scooping up to C3 after it (oldvox_timing.py --lead-in)
const LEAD_IN = REVEAL ? 0.06 : 0;
// INTERNATIONAL (@jeffrey 2026-12-04: "a danish translated version of this track … the whole
// thing translated … an internationalization path for it"): --lang <code> reads
// pop/imab/i18n/<code>.json — his lead sung in it (bin/i18n.mjs says it, bin/lingua.py sings
// it on the tune, syllable for syllable), his intro and Prutti's lines said in it — and
// bakes imab-hitbaker-reveal-<code>. The human choir takes stay as they were sung.
const LANG = process.argv.includes("--lang") ? process.argv[process.argv.indexOf("--lang") + 1] : null;
const LX = LANG ? `-${LANG}` : "";
if (LANG) process.env.IMAB_LANG = LANG;
const vocalPickup = REVEAL ? -LEAD_IN : TONE && !CLASSIC_TONE ? 0.28 : 0;
const LOOP_PASSES = REVEAL ? [[8, 0.95],   // pass 1 up: "i'm" was hard to hear under the drop
   [24, 0.96], [32, 1], [56, 1], [76, 1], [84, 1.08]]
  : [[0, 0.58], [8, 0.72], [24, 0.96], [32, 1], [40, 0.78], [56, 1], [72, 0.84], [88, 1.08]];
// reveal: the bars where he is singing; the band gets busy in all the others
const sungBar = (bar) => LOOP_PASSES.some(([start]) => bar >= start && bar < start + 8);
const LOOP_BARS = [];
for (const [start] of LOOP_PASSES) {
  const previous = LOOP_BARS.at(-1);
  if (previous && previous[1] === start) previous[1] = start + 8;
  else LOOP_BARS.push([start, start + 8]);
}
LOOP_BARS.at(-1)[1] += 2; // Let the band's cadence ring after the last "room".
if (STORY && JS) throw new Error("--story requires the C engine for its bar edits");
// reveal opens on a piano intro (@jeffrey 2026-12-04: "we could sort of do a full
// piano intro", the hammering "used there to drop into the kick and claps")
// …and runs ~30 s shorter, "more of a poppy hit": the first half of verse 2 and the
// eight bars between chorus 2 and the break are cut (98 → 82 bars)
// --reveal, 2:00 (@jeffrey 2026-12-04: "more like 2 minutes … it gets a little repetitive"):
// intro, pass 1, the call, the butters into chorus 1, then straight to the break, the finale
// and the bedroom — four passes, not six
const RELEASE_BARS = REVEAL ? [[100, 104], [0, 32], [72, 98]] : LOOP ? LOOP_BARS : STORY ? STORY_BARS : TWO ? [[0, 9], [21, 44], [52, 56], [72, 88], [92, 98]] : [[0, 16], [20, 48], [52, 84], [88, 98]];
const NAME = (process.env.IMAB_NAME || (CLOSURE_AIR ? "imab-hitbaker-word-comp-air" : REVEAL ? "imab-hitbaker-reveal" : CLOSURE_GATE ? "imab-hitbaker-word-comp-gate" : WORD_COMP ? "imab-hitbaker-word-comp" : PAIRED ? "imab-hitbaker-paired" : CLASSIC_TONE ? "imab-hitbaker-oldvox-tone" : CLEAN ? "imab-hitbaker-tone-clean" : TONE ? "imab-hitbaker-tone" : FLOW ? "imab-hitbaker-flow" : LOOP ? "imab-hitbaker-loop" : PRISM ? "imab-hitbaker-prism" : POCKET ? "imab-hitbaker-pocket" : STORY ? "imab-hitbaker-story" : TWO ? "imab-hitbaker-release2min" : RELEASE ? "imab-hitbaker-release1" : BACH ? "imab-hitbaker-bach8" : OLDVOX ? "imab-hitbaker-oldvox1" : PLAIN ? "imab-hitbaker-plain1" : LEAN ? "imab-hitbaker-angel1" : "imab-hitbaker-demo1")) + LX;
const BARS = LEAN ? 98 : 100, TAIL = LEAN ? 2.4 : 2.5;
// --reveal composes four more intro bars past the end (100-103) and the release edit plays
// them first, so the drop lands at bar 12 (≈0:23; @jeffrey: "what if the drop moved to like 0:22")
const INTRO_EXT = REVEAL ? [100, 104] : null;
const NT = Math.ceil(((INTRO_EXT ? INTRO_EXT[1] + 0.5 : BARS) * BAR + (INTRO_EXT ? 0 : TAIL)) * SR);
const T = (b) => b * BAR;

// THE POP PASS (@jeffrey 2026-12-05: "the overall mix could be sharper more poppier …
// analyze it for audibility especially in the busier section … make sure the beat and
// percussion and melody are all consonant … keep things related"). bin/mixstudy.py read a
// stem of every bus (c/hitbaker HB_SOLO) and found: the piano 3-8 dB over him in the word
// band (500 Hz-5 kHz) through the finale, his consonants 8-27 dB under the rest, the hats
// 30 dB under the piano; the kick on G#, the rock snares a quarter-tone under G#, the toms
// between notes, a 95 Hz tone in the shaker, the bubbles a C# major triad, the bells' upper
// partial on C#. Everything this pass does is behind POP; --no-pop bakes v10's mix.
const POP = REVEAL && !process.argv.includes("--no-pop");
// the strongest partial of a drum's body after its attack (a Goertzel scan in 5-cent steps
// over 350 ms), or 0 where the body is noise — nothing there stands 6× over the scan's median
const bodyHz = (y, lo, hi) => {
  let pk = 0, on = 0; for (const v of y) pk = Math.max(pk, Math.abs(v));
  while (on < y.length && Math.abs(y[on]) < 0.1 * pk) on++;
  const a = on + Math.round(0.03 * SR), n = Math.min(Math.round(0.35 * SR), y.length - a);
  if (n < 2048) return 0;
  const win = new Float32Array(n); for (let i = 0; i < n; i++) win[i] = y[a + i] * (0.5 - 0.5 * Math.cos(2 * Math.PI * i / n));
  const es = []; let best = 0, bestE = 0;
  for (let f = lo; f <= hi; f *= 2 ** (5 / 1200)) {
    const c = 2 * Math.cos(2 * Math.PI * f / SR); let s1 = 0, s2 = 0;
    for (let i = 0; i < n; i++) { const s0 = win[i] + c * s1 - s2; s2 = s1; s1 = s0; }
    const e = s1 * s1 + s2 * s2 - c * s1 * s2; es.push(e);
    if (e > bestE) { bestE = e; best = f; }
  }
  es.sort((p, q) => p - q);
  return bestE > 6 * es[es.length >> 1] ? best : 0;
};
// IN KEY: a drum resampled so its body lands on the nearest note of the home chord — C or
// G under a kick, C, E or G under a snare or a tom. The record is in C major / A minor.
const IN_KEY = [[/(^|[/-])kick(-deep)?[-.]/, 35, 130, [0, 7]], [/snare/, 120, 420, [0, 4, 7]], [/tom-/, 50, 320, [0, 4, 7]]];
const inKey = (wav, y) => {
  const rule = IN_KEY.find(([re]) => re.test(wav.split("/").pop()));
  if (!rule) return y;
  const [, lo, hi, pcs] = rule, hz = bodyHz(y, lo, hi);
  if (!hz) return y;
  const midi = 69 + 12 * Math.log2(hz / 440);
  let to = Math.round(midi), d = 99;
  for (let m = Math.floor(midi) - 6; m <= Math.ceil(midi) + 6; m++) if (pcs.includes(((m % 12) + 12) % 12) && Math.abs(m - midi) < d) { d = Math.abs(m - midi); to = m; }
  const cents = 100 * (to - midi);
  if (Math.abs(cents) < 4) return y;
  console.log(`in key: ${wav.split("/").pop()} ${hz.toFixed(1)} Hz → ${["C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B"][to % 12]}${Math.floor(to / 12) - 1} (${cents > 0 ? "+" : ""}${cents.toFixed(0)} cents)`);
  const rate = 2 ** (cents / 1200), n = Math.floor((y.length - 1) / rate), out = new Float32Array(n);
  for (let i = 0; i < n; i++) { const x = i * rate, k = Math.floor(x), f = x - k; out[i] = y[k] * (1 - f) + (y[k + 1] ?? 0) * f; }
  return out;
};
const f32Cache = new Map();
const readF32 = (wav) => {
  if (f32Cache.has(wav)) return f32Cache.get(wav);
  const raw = readF32Raw(wav), y = POP ? inKey(wav, raw) : raw;
  f32Cache.set(wav, y);
  return y;
};
const readF32Raw = (wav) => {
  const raw = `${WORK}/.hb.f32`;
  sh("ffmpeg", ["-hide_banner", "-loglevel", "error", "-y", "-i", wav,
    "-f", "f32le", "-ac", "1", "-ar", String(SR), raw]);
  const b = readFileSync(raw);
  const n = Math.floor(b.length / 4);
  return new Float32Array(b.buffer.slice(b.byteOffset, b.byteOffset + n * 4));
};
// the REAL kit (CC0 Freesound one-shots via fetch-real-kit.mjs) wins
// where it exists — real percussion is noise + transient, which is the
// chart's percussive weight; the synth kit keeps the lane's doors/bells
const REAL = resolve(HERE, "../samples/real");
const S = {};
for (const name of ["kick", "hat-closed", "hat-open", "shaker", "snare",
  "clap", "click-door", "reverse-kick", "reverse-bell"]) {
  const real = `${REAL}/${name}.wav`, kit = `${KIT}/${name}.wav`;
  const path = existsSync(real) ? real : existsSync(kit) ? kit : null;
  if (path) S[name] = readF32(path);
}
const XY = {};
for (const n of ["C5", "G5", "C6"]) XY[n] = readF32(`${KIT}/xylo-${n}.wav`);

let seed = 808;
const rnd = () => { seed = (seed * 1103515245 + 12345) & 0x7fffffff; return seed / 0x7fffffff - 0.5; };
const eager = () => Math.max(-0.006, Math.min(0.005, rnd() * 0.01));
const repitch = (y, rate) => {
  const n = Math.floor((y.length - 1) / rate), out = new Float32Array(n);
  for (let i = 0; i < n; i++) { const x = i * rate, k = Math.floor(x), f = x - k; out[i] = y[k] * (1 - f) + (y[k + 1] ?? 0) * f; }
  return out;
};
// A hall (Freeverb: eight damped combs into four allpasses), wet only. `spread` shifts
// the comb lengths so a left and a right call decorrelate into a stereo room.
const hall = (x, { room = 0.84, damp = 0.25, tail = 2.2, spread = 0 } = {}) => {
  const k = SR / 44100, n = x.length + Math.round(tail * SR), out = new Float32Array(n);
  const combs = [1116, 1188, 1277, 1356, 1422, 1491, 1557, 1617].map((l) => ({ b: new Float32Array(Math.round((l + spread) * k)), i: 0, f: 0 }));
  const aps = [556, 441, 341, 225].map((l) => ({ b: new Float32Array(Math.round((l + spread) * k)), i: 0 }));
  for (let t = 0; t < n; t++) {
    const inp = (x[t] ?? 0) * 0.015;
    let acc = 0;
    for (const c of combs) { const o = c.b[c.i]; c.f = o * (1 - damp) + c.f * damp; c.b[c.i] = inp + c.f * room; c.i = (c.i + 1) % c.b.length; acc += o; }
    for (const a of aps) { const o = a.b[a.i]; const v = -acc + o; a.b[a.i] = acc + o * 0.5; a.i = (a.i + 1) % a.b.length; acc = v; }
    out[t] = acc;
  }
  return out;
};
// ── THE BAKE: every sound below lands on a named bus through these
// helpers. In C mode they write score lines and the engine plays them; in
// --js mode they mix here ─────────────────────────────────────────────
const SCORE = [`sr ${SR}`, `frames ${NT}`];
const busName = new Map();
const BUS = (name) => {
  const b = new Float32Array(JS ? NT : 1);
  busName.set(b, name);
  SCORE.push(`bus ${name}`);
  return b;
};
const BAKE_DIR = `${WORK}/bake`;
if (!JS) mkdirSync(BAKE_DIR, { recursive: true });
const smpId = new Map();
const smp = (y) => {
  let id = smpId.get(y);
  if (id === undefined) {
    id = smpId.size;
    smpId.set(y, id);
    const path = `${BAKE_DIR}/s${id}.f32`;
    writeFileSync(path, Buffer.from(y.buffer, y.byteOffset, y.length * 4));
    SCORE.push(`smp ${id} ${path}`);
  }
  return id;
};
// --reveal: THE BEDROOM. From bar 84 nothing but the upright and his own voice (and its
// halo) takes a new sound; what is ringing rings out (@jeffrey 2026-12-04: "then tone it
// back down to bedroom and hammer piano by the end")
// the bedroom starts at 92: the rock kit, the guitars and the bass drive under the room
// choir first (@jeffrey 2026-12-04: "we should bring in the rock drums and the breaks
// towards the end")
const BEDROOM_FROM = 92, BEDROOM_KEEP = new Set(["keys", "vox", "halo", "toy", "rock", "egg"]);   // egg: the hand shaker plays the bedroom out   // the toy piano and the rock kit play into the bedroom
const outOfBedroom = (buf, t) => REVEAL && t >= BEDROOM_FROM * (4 * 60 / 124) - 0.02 && !BEDROOM_KEEP.has(busName.get(buf)) && !/^(harm|room|ad)/.test(busName.get(buf));
// THE LAST VERSE ARRIVES IN TURNS (@jeffrey 2026-12-06: "tone down the orchestration on the
// opening bars of that last verse so it sounds a bit r&b smooth for a bar or two until it
// jumps back to the extreme … all the instruments arrive staggered"; --no-smooth-verse is
// the old wall). From the room choir's downbeat (bar 84) it is him, the choir, the piano a
// little under, the bass and sub, and a soft kick and backbeat. Then, in beats from that
// downbeat: the ride at 6 (smooth eighths, below), the kit to full and the left guitar at 8,
// the right guitar at 10, the acid line, the bells and mallets and every texture at 12 —
// bar 87 is the wall again.   [arrives at beat, level until then]
const SMOOTH = REVEAL && !process.argv.includes("--no-pop") && !process.argv.includes("--no-smooth-verse");
const ARRIVALS = [[/^(hat|open|shakl|shakr|brush)$/, 6, 0], [/^(kick|back)$/, 8, 0.6], [/^keys$/, 8, 0.75], [/^(rock|crash|click|gun|stamp|clank|gtrL)$/, 8, 0],
  [/^gtrR$/, 10, 0], [/^(acid|glock|xylo|bell|ding|harp|horn|rail|toy|stab|stabecho|wash|wash2|mach|egg|glitchL|glitchR|bubL|bubR|fishL|fishR|heal|spokes|fan|cards|mat|air|osc)$/, 12, 0]];
// THE CALL IS A BREAK (@jeffrey 2026-12-06: "lets see if we can resolve all that percussion
// better maybe by making that section more drum n bass, after the first verse while they
// are talking"; --no-dnb gives the puzzle, the cymbals and the word toms back). Bars 16-23
// had three ideas at once — the twisted kit, a cymbal solo and toms on his syllables. Now
// it is one drummer playing a breakbeat on the record's own grid (see dnbBar).
const DNB = REVEAL && !process.argv.includes("--no-pop") && !process.argv.includes("--no-dnb");
const CYMBALS = !DNB && REVEAL && !process.argv.includes("--no-pop") && !process.argv.includes("--no-cymbals") && !process.argv.includes("--no-word-drums");
let arriveBypass = false;
const arrivingName = (name, t) => {
  if (!SMOOTH || arriveBypass) return 1;
  const b = (t - 84 * (4 * 60 / 124)) / (60 / 124);
  if (b < -0.02 || b >= 12) return 1;
  for (const [re, at, lvl] of ARRIVALS) if (re.test(name)) return b < at - 0.02 ? lvl : 1;
  return 1;
};
const arriving = (buf, t) => arrivingName(busName.get(buf), t);
// a kick's press on the rest of the band follows the kick: while it is still arriving
// (60% through the first two bars of the last verse) it presses 60% as hard. @jeffrey
// 2026-12-06, "at 1:33-34 i hear a pop in the 'aaaaa'": the full press with a soft kick
// cut the held harmonies with nothing to cover it.
const duckDepth = (t) => DUCK_DEPTH * arrivingName("kick", t);
const put = (buf, y, t, g) => {
  if (outOfBedroom(buf, t)) return;
  g *= arriving(buf, t); if (!g) return;
  if (!JS) { if (y && y.length) SCORE.push(`put ${busName.get(buf)} ${smp(y)} ${t} ${g}`); return; }
  const a = Math.floor(t * SR); if (a < 0 || a >= NT) return;
  const z = Math.min(NT, a + y.length);
  for (let j = 0; a + j < z; j++) buf[a + j] += y[j] * g;
};
// a placed sample with fades: in over fadeIn samples, out over the last
// fadeOut samples before lim (0 = no fade); plays min(length, lim) samples
const putf = (buf, y, t, g, fadeIn, lim, fadeOut) => {
  if (outOfBedroom(buf, t)) return;
  g *= arriving(buf, t); if (!g) return;
  if (!JS) { if (y && y.length) SCORE.push(`putf ${busName.get(buf)} ${smp(y)} ${t} ${g} ${fadeIn} ${lim} ${fadeOut}`); return; }
  const a = Math.floor(t * SR);
  for (let j = 0; j < y.length && j < lim && a + j < NT; j++) {
    if (a + j < 0) continue;
    let f = fadeIn > 0 ? Math.min(j / fadeIn, 1) : 1;
    if (fadeOut > 0) f = Math.min(f, Math.max(0, (lim - j) / fadeOut));
    buf[a + j] += y[j] * f * g;
  }
};
const mar = (ev, buf) => {
  if (outOfBedroom(buf, ev.startSec)) return;
  if (!JS) { SCORE.push(`mar ${busName.get(buf)} ${ev.startSec} ${ev.midi} ${ev.durSec} ${ev.gain} ${ev.preset} ${ev.decayMul ?? 1}`); return; }
  mixEventMarimba(ev, buf, { sampleRate: SR });
};
// the sub's offbeat hit: a tanh-driven sine, n samples, exponential tail
const subHit = (buf, t, f, n, tau, g) => {
  if (!JS) { SCORE.push(`sub ${busName.get(buf)} ${t} ${f} ${n} ${tau} ${g}`); return; }
  const at = Math.floor(t * SR);
  for (let j = 0; j < n && at + j < NT; j++) {
    const s = j / SR;
    const env = Math.min(s / 0.005, 1) * Math.exp(-s / tau);
    buf[at + j] += Math.tanh(2.2 * Math.sin(2 * Math.PI * f * s)) * env * g;
  }
};
// a held sine: linear in over atk, out over rel before n, and an amplitude
// lfo of the given depth whose clock is the record's (lfoT0 + t)
const sineTone = (buf, t, n, f, g, atk, rel, lfo, lfoT0, depth) => {
  if (!JS) { SCORE.push(`sine ${busName.get(buf)} ${t} ${n} ${f} ${g} ${atk} ${rel} ${lfo} ${lfoT0} ${depth}`); return; }
  const a = Math.floor(t * SR);
  for (let j = 0; j < n && a + j < NT; j++) {
    const s = j / SR;
    const env = Math.min(s / atk, 1) * Math.min((n / SR - s) / rel, 1);
    buf[a + j] += Math.sin(2 * Math.PI * f * s) * g * env
      * ((1 - depth) + depth * Math.sin(2 * Math.PI * lfo * (lfoT0 + s)));
  }
};
const wob = (buf, opts) => {
  if (!JS) { SCORE.push(`wobble ${busName.get(buf)} ${opts.target} ${opts.rate} ${opts.depth} ${opts.baseCutoffHz ?? 2000}`); return; }
  applyWobble(buf, opts);
};

// ── FORM: no intro at all — the record opens ON the voice, bar 0,
// full band under it ─────────────────────────────────────────────────
const SEC = (bar) =>
  bar < 8 ? "chorus0" : bar < 20 ? "verse1"
  : bar < 24 ? "pre1" : bar < 40 ? "chorus1" : bar < 52 ? "verse2"
  : bar < 56 ? "pre2" : bar < 72 ? "chorus2" : bar < 76 ? "break"
  : bar < 96 ? "finale" : "peel";
const inBreak = (bar) => bar >= 72 && bar < 76;
const CHORUS_DOORS = [0, 24, 56, 76];

// ── HARMONY: verse = README hook cycle (Am Am G G C C F G),
// chorus = the sacred bed's own map (C C F F C C C C), pre = F F G G,
// break = G pedal (the dominant hands the drop back to C) ─────────────
const VERSE8 = ["Am", "Am", "G", "G", "C", "C", "F", "G"];
const CHOR8 = ["C", "C", "F", "F", "C", "C", "C", "C"];
// --bach: verse 2 sings the same tune over a new bass line (Am F Dm G C Am
// F G), and the finale's last bar is the dominant the cadence resolves from
const VERSE8B = ["Am", "F", "Dm", "G", "C", "Am", "F", "G"];
const chord = (bar) => {
  // --reveal: the progression pushed forward to the drop (@jeffrey 2026-12-04: "feels like
  // the melody is supposed to start later … that chord progression should be pushed
  // forward to match the drop"). His first line is a C-major tune (C G C … G F E D C) —
  // the chorus map — so the drop takes it; the intro takes the verse's Am Am G G and
  // climbs F F G G, ending on the dominant the drop resolves
  if (REVEAL) {
    if (bar >= 100) return ["Am", "Am", "G", "G"][(bar - 100) % 4];
    if (bar < 4) return ["Am", "Am", "G", "G"][bar];
    if (bar < 8) return ["F", "F", "G", "G"][bar - 4];
    if (bar < 16) return CHOR8[bar - 8];
  }
  const s = SEC(bar);
  if (s === "verse1") return VERSE8[(bar - 8) % 8];
  if (s === "verse2") return (BACH ? VERSE8B : VERSE8)[(bar - 40) % 8];
  if (BACH && bar === 95) return "G";
  if (s === "pre1" || s === "pre2") return ["F", "F", "G", "G"][bar % 4];
  if (s === "break") return "G";
  if (s === "peel") return "C";
  const base = s === "chorus0" ? 0 : s === "chorus1" ? 24
    : s === "chorus2" ? 56 : 76;
  return CHOR8[(bar - base) % 8];
};
const BASSM = { Am: 45, G: 43, C: 48, F: 41, Dm: 50 };    // A2 G2 C3 F2 D3
const SUBM = { Am: 33, G: 31, C: 24, F: 29, Dm: 26 };     // A1 G1 C1 F1 D1
// rootless jazz voicings, comping register E4–E5 — the bass owns the
// root, the comp owns the color (7ths and 9ths, not block triads)
const COMP = {
  Am: [[64, 67, 72], [67, 72, 76, 79]],                   // Am7 · Am7(9)
  G:  [[65, 71, 74], [62, 65, 71]],                       // G7 · G7 low
  C:  [[64, 67, 71], [64, 69, 72]],                       // Cmaj7 · C6
  F:  [[65, 69, 72], [69, 72, 76]],                       // Fmaj7 · Fmaj7 rootless
  Dm: [[65, 69, 72], [64, 65, 69, 72]],                   // Dm7 · Dm9
};
const CH = { C: [48, 55, 64, 72, 79], F: [53, 57, 60, 69, 77],
  G: [43, 55, 62, 71, 79], Am: [45, 57, 64, 69, 76], Dm: [50, 57, 62, 65, 69] };
// --bach: the way in is a music box. Kit, bass and comp wait until these bars
const QUIET_UNTIL = { kick: 4, back: 8, sub: 4, hat: 4, open: 8, shak: 4, wash: 8, comp: 4, bass: 2 };
const QUIET = (part, bar) => (REVEAL && (bar < 8 || part === "kick")) || (BACH && bar < (QUIET_UNTIL[part] ?? 0));
// --bach swings hard: the off-beat eighth falls at 70 % of its beat (past a triplet)
const SWING = BACH ? 0.70 : 0.5;

// ── BREATH: shallow now — chart LRA is a wall. Last half-bar of each
// 8-bar phrase dips decoratives to 0.68, never deeper ─────────────────
const RESTS = [8, 24, 40, 56, 88].map((d) => [T(d) - BAR / 2, T(d), 0.68]);
const gateAt = (t) => {
  for (const [a, b, depth] of RESTS) if (t >= a && t < b) return depth;
  return 1;
};

// ── KICK: four on the floor from bar 0, out only for the 4-bar break ──
const kickBuf = BUS("kick");
const KICKG = LEAN ? 1.0 : 0.8;   // LEAN: a present dance kick ("we need a kick too")
for (let b = 0; b < BARS * 4; b++) {
  const bar = Math.floor(b / 4), beat = b % 4;
  if (inBreak(bar) || QUIET("kick", bar)) continue;
  const g = KICKG * (beat === 0 ? 1.05 : 1) * (SEC(bar) === "finale" ? 1.06 : 1);
  put(kickBuf, S.kick, b * BEAT, g);
}
if (!LEAN) put(kickBuf, S.kick, T(BARS), 1.0);
// --bach: the BANG — a driven pitch-dropping sine (150 → 48 Hz in ~30 ms,
// 200 ms body) on every kick, for a kick that hits the chest
let BANG = null;
if (BACH) {
  const n = Math.floor(0.32 * SR), bang = new Float32Array(n);
  BANG = bang;
  let ph = 0;
  for (let j = 0; j < n; j++) {
    const t = j / SR;
    ph += 2 * Math.PI * (48 + 102 * Math.exp(-t / 0.03)) / SR;
    bang[j] = Math.tanh(2.2 * Math.sin(ph)) * Math.min(t / 0.0015, 1) * Math.exp(-t / 0.16);
  }
  for (let b = 0; b < BARS * 4; b++) {
    const bar = Math.floor(b / 4);
    if (inBreak(bar) || QUIET("kick", bar) || bar >= 96) continue;
    put(kickBuf, bang, b * BEAT, (b % 4 === 0 ? 0.95 : 0.85) * (SEC(bar) === "finale" ? 1.08 : 1));
  }
}
// the THUMP: a 52Hz decaying sine under every kick — the bassy kick
{
  const n = Math.floor(0.24 * SR), th = new Float32Array(n);
  for (let j = 0; j < n; j++) {
    const t = j / SR;
    th[j] = Math.sin(2 * Math.PI * 52 * t - 0.6 * Math.exp(-t / 0.02))
      * Math.min(t / 0.004, 1) * Math.exp(-t / 0.085);
  }
  for (let b2 = 0; b2 < BARS * 4; b2++) {
    if (inBreak(Math.floor(b2 / 4)) || QUIET("kick", Math.floor(b2 / 4))) continue;
    put(kickBuf, th, b2 * BEAT, LEAN ? 0.85 : 0.55);
  }
  if (LEAN) {   // beater: a 6 ms 3.2 kHz tick on every kick so it reads on small speakers
    const m = Math.floor(0.006 * SR), ck = new Float32Array(m);
    for (let j = 0; j < m; j++) ck[j] = Math.sin(2 * Math.PI * 3200 * j / SR) * Math.exp(-j / (0.0016 * SR));
    for (let b3 = 0; b3 < BARS * 4; b3++) if (!inBreak(Math.floor(b3 / 4)) && !QUIET("kick", Math.floor(b3 / 4))) put(kickBuf, ck, b3 * BEAT, 0.22);
  }
}

const duck = new Float32Array(JS ? NT : 1).fill(1);
// --bach pumps harder ("could use more side chaining", @jeffrey 2026-12-01): a deeper press, a slower exhale
const DUCK_DEPTH = BACH ? 0.85 : 0.72, DUCK_TAU = BACH ? 0.2 : 0.16;
if (!JS) { for (let b = 0; b < BARS * 4; b++) if (!inBreak(Math.floor(b / 4)) && !QUIET("kick", Math.floor(b / 4))) SCORE.push(`duck ${b * BEAT} ${duckDepth(b * BEAT).toFixed(3)} ${DUCK_TAU}`); }
else {
  // THE PUMP is a feature: deep press, slow exhale — the bed breathes
  // against the kick the whole record
  const win = Math.floor(0.5 * SR), tau = DUCK_TAU * SR;
  for (let b = 0; b < BARS * 4; b++) {
    if (inBreak(Math.floor(b / 4)) || QUIET("kick", Math.floor(b / 4))) continue;
    const at = Math.floor(b * BEAT * SR);
    for (let j = 0; j < win && at + j < NT; j++)
      duck[at + j] = Math.min(duck[at + j], 1 - DUCK_DEPTH * Math.exp(-j / tau));
  }
}

// ── BACKBEAT: the chart's perc-share lever. Snare+clap stack on 2 & 4
// everywhere but the break; finale doubles the clap ───────────────────
const backBuf = BUS("back");
const CLAP = S.clap ?? repitch(S.snare, 1.19);
const CLAP2 = repitch(CLAP, 1.12);
// noise body under the tonal snare — the kit's one-shots are modal
// synths and ring pitched, which HPSS (and ears) read as tonal; a real
// backbeat is mostly shaped noise
const NSNARE = (() => {
  const n = Math.floor(0.16 * SR), y = new Float32Array(n);
  let lp = 0, hp = 0;
  const aL = 1 - Math.exp(-2 * Math.PI * 9000 / SR);
  const aH = 1 - Math.exp(-2 * Math.PI * 1500 / SR);
  for (let j = 0; j < n; j++) {
    const w = rnd() * 2;
    lp += aL * (w - lp); hp += aH * (w - hp);
    const t = j / SR;
    y[j] = (lp - hp) * Math.min(t / 0.002, 1) * Math.exp(-t / 0.045);
  }
  return y;
})();
// --reveal (@jeffrey 2026-12-04: "the slap beat is a bit too high end" and
// "i miss some of the heavy percussive action of the oldvox version"): the
// oldvox stack comes back on 2 & 4 from bar 8, and every backbeat sample is
// low-passed at DARK_HZ (two one-poles, 12 dB/oct) so it lands in the chest.
const DARK_HZ = 3800;
const darken = (y, hz = DARK_HZ) => {
  if (!y || !y.length) return y;
  const a = 1 - Math.exp(-2 * Math.PI * hz / SR), z = new Float32Array(y.length);
  let p = 0, q = 0;
  for (let j = 0; j < y.length; j++) { p += a * (y[j] - p); q += a * (p - q); z[j] = q; }
  return z;
};
const BB = REVEAL
  ? { snare: darken(S.snare), noise: darken(NSNARE, 3200), clap: darken(CLAP), clap2: darken(CLAP2) }
  : { snare: S.snare, noise: NSNARE, clap: CLAP, clap2: CLAP2 };
const STACK_FROM = REVEAL ? 8 : 0;
for (let bar = STACK_FROM; bar < 96; bar++) {
  if ((BACH && !REVEAL) || inBreak(bar)) continue;      // --bach: the drummer below plays the backbeat
  if (REVEAL && arc(bar) >= 0.3) continue;              // reveal: the cube's rock snare takes 2 & 4 from here
  const fin = SEC(bar) === "finale";
  // reveal: the darkening takes ~2 dB of level, so make it up here
  const g = REVEAL ? 1.25 * (SEC(bar).startsWith("verse") ? 0.8 : 1) : 1;
  for (const beat of [1, 3]) {
    const t = T(bar) + beat * BEAT;
    put(backBuf, BB.snare, t + eager(), 3.6 * g);
    put(backBuf, BB.noise, t + eager(), 1.6 * g);
    put(backBuf, BB.clap, t + 0.004 + eager(), 2.8 * g);
    if (fin) put(backBuf, BB.clap2, t + 0.009 + eager(), 1.8 * g);
  }
}
if (!POCKET || REVEAL) { // the roll into the finale door
  const steps = [];
  for (let b = 74; b < 75; b += 0.25) steps.push(b);
  for (let b = 75; b < 76; b += 0.125) steps.push(b);
  for (const b of steps) put(backBuf, S.snare, T(b) + eager(), 0.10 + 0.20 * ((b - 74) / 2) ** 1.4);
  put(backBuf, S["reverse-kick"], T(76) - S["reverse-kick"].length / SR, 0.45);
}

// ── SUB: offbeat tanh sine on the roots, everywhere but the break ─────
const subBuf = BUS("sub");
for (let b = 0; b < 96 * 4; b++) {
  const bar = Math.floor(b / 4);
  if (inBreak(bar) || QUIET("sub", bar)) continue;
  const f = 440 * 2 ** ((SUBM[chord(bar)] - 69) / 12);
  subHit(subBuf, b * BEAT + BEAT / 2, f, Math.floor(0.34 * BEAT * SR), 0.34 * BEAT * 0.55, 0.15);
}

// ── BASS: marimba root+fifth dyads, half-note pulse — bass CHORDS,
// not lone roots (the fifth carries the harmony down low) ─────────────
const bassBuf = BUS("bass"), acidBuf = BUS("acid"), heyBuf = BUS("adHey"), clankBuf = BUS("clank"), harpBuf = BUS("harp"), ndL = BUS("ndL"), ndR = BUS("ndR"), glitchL = BUS("glitchL"), glitchR = BUS("glitchR"), guitL = BUS("guitL"), guitR = BUS("guitR"), rockBuf = BUS("rock"), oscBuf = BUS("osc"), toyBuf = BUS("toy"), cathL = BUS("harmCathL"), cathR = BUS("harmCathR"), bubL = BUS("bubL"), bubR = BUS("bubR"), humBufs = ["humL", "humC", "humR"].map((n) => BUS(n));
// THE MACHINE (@jeffrey 2026-12-04: "we still need some machine sounds"): the imab machine
// heard as a machine — it powers down when the first "room" fizzles, and boots back up
// before he wakes ("hey you guys"). All synthesized: relays, a drive, a charging whine,
// a servo, a fan, boot beeps
const machBuf = BUS("mach"), eggBuf = BUS("egg");
let machineAt = null;   // the intro machine, placed once the talk is laid (see THE PROJECTOR WAKES)
const MACH = (() => {
  let sd = 77;
  const rnd1 = () => ((sd = (sd * 1103515245 + 12345) & 0x7fffffff) / 0x3fffffff - 1);
  const buf = (sec) => new Float32Array(Math.round(sec * SR));
  // a relay: a bright tick and its bounce, through a resonance
  const relay = (f = 2200, bounce = 0.007) => { const y = buf(0.05); for (const [o, a] of [[0, 1], [bounce, 0.45]]) { const i0 = Math.round(o * SR); let p1 = 0, p2 = 0; const w = 2 * Math.PI * f / SR, r = 0.985; for (let i = 0; i < y.length - i0; i++) { const x = i < 90 ? rnd1() * (1 - i / 90) : 0; const v = x + 2 * r * Math.cos(w) * p1 - r * r * p2; p2 = p1; p1 = v; y[i0 + i] += a * 0.12 * v; } } return y; };
  // a whine: a sine with two harmonics gliding from f0 to f1 (exponential), shaped by env(u)
  const whine = (sec, f0, f1, env) => { const y = buf(sec); let ph = 0; for (let i = 0; i < y.length; i++) { const u = i / y.length; ph += f0 * (f1 / f0) ** u / SR; y[i] = (Math.sin(2 * Math.PI * ph) + 0.3 * Math.sin(4 * Math.PI * ph) + 0.12 * Math.sin(6 * Math.PI * ph)) * env(u) * 0.3; } return y; };
  // a fan: filtered noise with a blade buzz, spinning from rpm0 to rpm1
  const fan = (sec, b0, b1, env) => { const y = buf(sec); let ph = 0, lp = 0; for (let i = 0; i < y.length; i++) { const u = i / y.length, b = b0 + (b1 - b0) * u; ph += b / SR; lp += 0.08 * (rnd1() - lp); y[i] = lp * (0.6 + 0.4 * Math.sin(2 * Math.PI * ph)) * env(u) * 0.9; } return y; };
  // a drive seeking: clicks at random, each a tiny relay
  const drive = (sec, rate) => { const y = buf(sec), c = relay(3400, 0.003); let t = 0; while ((t += (0.3 + Math.abs(rnd1())) / rate) < sec - 0.05) { const i0 = Math.round(t * SR), a = 0.25 + 0.3 * Math.abs(rnd1()); for (let j = 0; j < c.length && i0 + j < y.length; j++) y[i0 + j] += a * c[j]; } return y; };
  // a servo: a buzzy motor, its pitch rising as it turns, with a gear ripple
  const servo = (sec, f0, f1) => { const y = buf(sec); let ph = 0, lp = 0; for (let i = 0; i < y.length; i++) { const u = i / y.length; ph += (f0 + (f1 - f0) * Math.sin(Math.PI / 2 * u)) / SR; const saw = 2 * (ph % 1) - 1; lp += 0.25 * (saw - lp); y[i] = lp * (0.7 + 0.3 * Math.sin(2 * Math.PI * 31 * i / SR)) * Math.min(1, u * 12, (1 - u) * 10) * 0.18; } return y; };
  // a beep: square-ish, a clean edge
  const beep = (f, sec) => { const y = buf(sec); for (let i = 0; i < y.length; i++) y[i] = Math.tanh(3 * Math.sin(2 * Math.PI * f * i / SR)) * Math.min(1, i / 48, (y.length - i) / 96) * 0.07; return y; };
  return { relay, whine, fan, drive, servo, beep };
})();
// --bach: in verse 2 and the finale the bass walks — root, third, fifth,
// then a step into the next bar's root — instead of standing on dyads
const DIAT = [0, 2, 4, 5, 7, 9, 11];
const isDiat = (m) => DIAT.includes(((m % 12) + 12) % 12);
const walk = (bar) => {
  const ch = chord(bar), r = BASSM[ch], next = BASSM[chord(Math.min(bar + 1, 95))];
  const third = r + (ch === "Am" || ch === "Dm" ? 3 : 4), fifth = r + 7;
  const dir = fifth > next ? 1 : -1;
  let lead = next + dir;
  while (!isDiat(lead)) lead += dir;
  [r, third, fifth, lead].forEach((m, q) => mar({ startSec: T(bar) + q * BEAT, midi: m,
    durSec: 0.95 * BEAT, gain: q === 0 ? 0.36 : 0.3, preset: "bass", decayMul: 0.55 }, bassBuf));
};
// VSCO Community Edition pizzicato bass (CC0). Keep the finger attack and
// alternate the two recorded strokes. The electronic sub still owns the octave below.
if (PRISM) {
  const dir = resolve(HERE, "../../gundrum/assets/upright");
  const takes = JSON.parse(readFileSync(resolve(dir, "SOURCES.json"), "utf8")).sounds
    .filter(take => take.file.startsWith("vsco/upright-pizz-") && take.layer === 1);
  const notes = new Map();
  let stroke = 0;
  const pluck = (midi, t, beats, level) => {
    const rr = 1 + stroke++ % 2, key = midi + ":" + rr;
    if (!notes.has(key)) {
      const take = takes.filter(x => x.rr === rr).reduce((a, b) =>
        Math.abs(a.midi - midi) <= Math.abs(b.midi - midi) ? a : b);
      const recording = readF32(resolve(dir, take.file));
      let peak = 0;
      for (const v of recording) peak = Math.max(peak, Math.abs(v));
      const cents = take.measuredAttackCents ?? 0;
      const tuned = repitch(recording, 2 ** ((midi - take.midi - Math.max(-40, Math.min(40, cents)) / 100) / 12));
      notes.set(key, tuned.map(v => Math.tanh(1.28 * v / peak)));
    }
    const y = notes.get(key);
    putf(bassBuf, y, t, level, 64, Math.min(y.length, Math.round(beats * BEAT * SR)), Math.round(SR * 0.07));
  };
  for (let bar = REVEAL ? 8 : 2; bar < 96; bar++) {   // reveal: the intro is the upright alone ("i like it all being piano")
    if (inBreak(bar) && !REVEAL) continue;            // reveal: the bass holds the floor through the break (barsound: "thin")
    const root = BASSM[chord(bar)] - 12, verse = SEC(bar).startsWith("verse");
    pluck(root, T(bar) + 0.008, verse ? 1.65 : 1.25, 0.86);
    pluck(bar % 2 ? root + 7 : root + 12, T(bar) + (verse ? 2.04 : 1.75) * BEAT, 0.83, 0.59);
    if (!verse && bar % 2) pluck(BASSM[chord(bar + 1)] - 12, T(bar) + 3.50 * BEAT, 0.37, 0.43);
  }
}
for (let bar = 0; bar < 96; bar++) {
  if (PRISM || inBreak(bar) || QUIET("bass", bar)) continue;
  if (BACH && (SEC(bar) === "verse2" || SEC(bar) === "finale")) { walk(bar); continue; }
  const root = BASSM[chord(bar)];
  for (const half of [0, 2]) {
    mar({ startSec: T(bar) + half * BEAT, midi: root,
      durSec: 2 * BEAT, gain: 0.3, preset: "bass", decayMul: 0.8 }, bassBuf, { sampleRate: SR });
    mar({ startSec: T(bar) + half * BEAT, midi: root + 7,
      durSec: 2 * BEAT, gain: 0.18, preset: "bass", decayMul: 0.8 }, bassBuf, { sampleRate: SR });
  }
  // the tenth on beat 3 leans the chord's color into the bar
  mar({ startSec: T(bar) + 2 * BEAT, midi: root + 12 +
    (chord(bar) === "Am" || chord(bar) === "Dm" ? 3 : 4),
    durSec: 1.5 * BEAT, gain: 0.14, preset: "bass", decayMul: 0.7 }, bassBuf, { sampleRate: SR });
}

// ── COMP: jazz accompaniment, not a machine. Rootless 7th/9th
// voicings comped in patterns a player would choose — Charleston,
// pushes into the next bar, laid-back strums, velocities that breathe.
// One pattern per two-bar phrase, seeded, so it grooves but never
// loops mechanically ─────────────────────────────────────────────────
const stabBuf = BUS("stab"), stabEchoBuf = BUS("stabecho");
// each pattern: [beat, weight] — beats > 4 are ANTICIPATIONS and take
// the NEXT bar's chord (the push is what makes it jazz)
const COMP_PATTERNS = [
  [[1, 1], [2.5, 0.8]],                     // Charleston
  [[1.5, 0.9], [4.5, 1]],                   // and-of-1, push into next
  [[2.5, 0.85], [4, 0.7]],
  [[1, 0.9], [3.5, 0.75], [4.5, 0.9]],      // busy turn w/ push
  [[2, 0.8]],                               // one lean chord
  [[1.5, 0.85], [3, 0.7]],
  [[1, 0.9, "hold"]],                       // whole bar rings — sustain
  [[1, 0.85, "hold"], [4.5, 0.8]],          // held chord, then the push
];
const lay = () => 0.006 + Math.abs(rnd()) * 0.022;        // behind the beat
for (let bar = 0; bar < 96; bar++) {
  if (BACH || inBreak(bar) || QUIET("comp", bar)) continue;   // --bach: the grand below plays instead
  const s = SEC(bar);
  const g = s.startsWith("verse") ? 1.0 : s.startsWith("pre") ? 1.2
    : s === "finale" ? 1.3 : 1.15;
  const pat = COMP_PATTERNS[Math.floor((0.5 + rnd()) * COMP_PATTERNS.length)
    % COMP_PATTERNS.length];
  for (const [beat, w, hold] of pat) {
    const push = beat > 4;
    const ch = chord(push ? Math.min(bar + 1, BARS - 1) : bar);
    const voicing = COMP[ch][Math.abs(Math.floor(rnd() * 4)) % COMP[ch].length];
    const t = T(bar) + (beat - 1) * BEAT + lay();
    const dur = (hold ? 3.6 : push ? 1.1 : 0.55 + Math.abs(rnd()) * 0.5) * BEAT;
    // a grace slide from a half-step below, sometimes — the player leans in
    const grace = !hold && rnd() > 0.22;
    // strummed, top note leads, each voice its own touch
    voicing.forEach((midi, vi) => {
      const vel = w * (0.75 + Math.abs(rnd()) * 0.45) * (1 - vi * 0.08);
      if (grace)
        mar({ startSec: t - 0.07 + vi * 0.01, midi: midi - 1,
          durSec: 0.08, gain: g * vel * 0.4 * gateAt(t),
          preset: "vibraphone", decayMul: 0.3 }, stabBuf, { sampleRate: SR });
      mar({ startSec: t + vi * (0.012 + Math.abs(rnd()) * 0.014),
        midi, durSec: dur, gain: g * vel * gateAt(t),
        preset: "vibraphone", decayMul: hold ? 2.4 : 0.9 }, stabBuf, { sampleRate: SR });
      // octave pop on the top note, occasionally — a little grin
      if (vi === voicing.length - 1 && rnd() > 0.3)
        mar({ startSec: t + 0.02, midi: midi + 12,
          durSec: 0.3 * BEAT, gain: g * vel * 0.45 * gateAt(t),
          preset: "vibraphone", decayMul: 0.4 }, stabBuf, { sampleRate: SR });
    });
    // soft echo throw opposite side, one comp late
    if (!push && rnd() > 0.1)
      voicing.forEach((midi, vi) => {
        mar({ startSec: t + 0.75 * BEAT + vi * 0.012, midi,
          durSec: dur * 0.6, gain: g * w * 0.28 * gateAt(t),
          preset: "vibraphone", decayMul: 0.6 }, stabEchoBuf, { sampleRate: SR });
      });
  }
  // a playful little run into the next phrase — every 4th bar, usually
  if (bar % 4 === 3 && rnd() > -0.2) {
    const scale = [60, 62, 64, 65, 67, 69, 71, 72, 74, 76];
    const startIdx = 3 + Math.abs(Math.floor(rnd() * 8)) % 5;
    const dirn = rnd() > 0 ? 1 : -1;
    const nNotes = 3 + Math.abs(Math.floor(rnd() * 4)) % 3;
    for (let k = 0; k < nNotes; k++) {
      const midi = scale[Math.max(0, Math.min(scale.length - 1,
        startIdx + k * dirn))];
      const tt = T(bar) + (3 + k * 0.33) * BEAT + lay();
      mar({ startSec: tt, midi, durSec: 0.4 * BEAT,
        gain: g * (0.5 + Math.abs(rnd()) * 0.3) * gateAt(tt),
        preset: "vibraphone", decayMul: 0.5 }, stabBuf, { sampleRate: SR });
    }
  }
}

// ── HATS: eighths with a lifted gain law (chart weight), sixteenth
// fills at phrase turns; opens breathe on the offbeats ────────────────
const hatBuf = BUS("hat"), openBuf = BUS("open");
for (let e = 0; e < BARS * 8; e++) {
  const t = e * BEAT / 2, bar = Math.floor(t / BAR), off = e % 2 === 1;
  if (bar >= 96) continue;
  if (inBreak(bar) && !off) continue;                    // break keeps offbeats only
  if (BACH) continue;                                     // --bach: the drummer below plays the hats
  const g = (off ? 3.3 : 1.8) * (SEC(bar) === "finale" ? 1.1 : 1) * gateAt(t);
  put(hatBuf, S["hat-closed"], t + eager(), g);
}
for (let bar = 7; bar < 96 && !BACH; bar += 4) {       // sixteenth turn fills
  if (inBreak(bar)) continue;
  for (let k = 0; k < 4; k++)
    put(hatBuf, S["hat-closed"], T(bar) + (3 + k / 4) * BEAT + eager(), 0.7 + 0.2 * k);
}
for (let e = 0; e < BARS * 8; e++) {
  const t = e * BEAT / 2, bar = Math.floor(t / BAR), off = e % 2 === 1;
  if (BACH || !off || bar >= 96 || inBreak(bar)) continue;
  const beatIdx = Math.floor((e % 8) / 2);
  if (beatIdx === 1 || beatIdx === 3)
    put(openBuf, S["hat-open"], t + eager(), 1.8 * gateAt(t));
}

// ── SHAKER: sixteenths, staged wide by alternating sides ──────────────
const shakL = BUS("shakl"), shakR = BUS("shakr");
for (let s = 0; !POCKET && s < 96 * 16; s++) {
  // --bach: sixteenths swung with the drummer (the second of each pair late)
  const t = s * BEAT / 4 + (BACH && s % 2 ? (SWING - 0.5) * BEAT / 2 : 0), bar = Math.floor(t / BAR);
  if (QUIET("shak", bar)) continue;
  const wave = 0.5 + 0.5 * Math.sin(s * Math.PI / 8 + 0.7);
  let g = (0.5 + 0.4 * wave);
  if (inBreak(bar)) g *= 1.25;                           // the break keeps ticking
  put(s % 2 ? shakL : shakR, S.shaker, t - 0.004 + Math.abs(rnd()) * 0.006, g * gateAt(t));
}

// ── --bach: THE DRUMMER. A jazz drummer over the house kick, every bar
// written as if by hand and none the same: a ride in spang-a-lang swung
// hard (the off-beat at 70 % of the beat, past a triplet), the hat's foot
// on two and four, brushes going "swirl, two, three" through every beat
// (a sweep on the beat, taps on the triplet's second and third), ghost
// notes that move, fills on the drums at the phrase turns, a crash at the
// doors. Real kit (DRSKit, DrumGizmo, CC BY 4.0) and real brushes; the
// timing humanized — each hit pushed or dragged a few milliseconds the way
// a hand would, the backbeat laid back ─────────────────────────────────
const brushBuf = BUS("brush"), crashBuf = BUS("crash");
const stampBuf = BUS("stamp"), gunBuf = BUS("gun"), healBuf = BUS("heal");
if (BACH) {
  const RK = resolve(HERE, "../../gundrum/assets/rockkit"), BR = resolve(HERE, "../../gundrum/assets/brushes");
  const loud = (y) => { let pk = 0; for (const v of y) pk = Math.max(pk, Math.abs(v)); const g = pk ? 1 / pk : 1; return y.map((v) => v * g); };
  const kit = (dir, names) => names.map((n) => `${dir}/${n}.wav`).filter(existsSync).map((f) => loud(readF32(f)));
  const RIDE = kit(RK, ["rock-ride-bow-v1-01", "rock-ride-bow-v1-02", "rock-ride-bow-v2-01", "rock-ride-bow-v2-02"]);
  const BELL = kit(RK, ["rock-ride-bell-01", "rock-ride-bell-02"]);
  const PEDAL = kit(RK, ["rock-hat-pedal-01", "rock-hat-pedal-02"]);
  const SNARE = kit(RK, ["rock-snare-v2-01", "rock-snare-v2-02", "rock-snare-v2-03", "rock-snare-v2-04"]).map((y) => REVEAL ? darken(y) : y);
  const GHOST = kit(RK, ["rock-snare-ghost-01", "rock-snare-ghost-02", "rock-snare-ghost-03"]);
  const STICK = kit(RK, ["rock-snare-sidestick-01", "rock-snare-sidestick-02"]).map((y) => REVEAL ? darken(y) : y);
  const KICK = kit(RK, ["rock-kick-v2-01", "rock-kick-v2-02", "rock-kick-v2-03"]);
  const TOMS = kit(RK, ["rock-tom-high-v1-01", "rock-tom-high-v1-02", "rock-tom-floor-v1-01", "rock-tom-floor-v1-02"]);
  const CRASH = kit(RK, ["rock-crash-01-room", "rock-crash-02-room"]);
  const SWISH = kit(BR, ["brush-snare-swish-01", "brush-snare-swish-02", "brush-snare-swish-03"]);
  const TAP = kit(BR, ["brush-snare-tap-01", "brush-snare-tap-02", "brush-snare-tap-03", "brush-snare-tap-04"]);
  // the gun kit (pop/wattajetta/assets/guns, CC0), each shot cut short like gunrunmicro's
  const GUNDIR = resolve(HERE, "../../wattajetta/assets/guns");
  const gun = (names) => names.map((n) => [`${GUNDIR}/${n}.wav`, `${GUNDIR}/${n}.mp3`].find(existsSync)).filter(Boolean).map((f) => loud(readF32(f)));
  const GSHOT = gun(["m4-shot-01", "m4-shot-02"]), GLOCK = gun(["pistol-9mm-shot-01", "pistol-9mm-shot-02"]);
  const GCLICK = gun(["pistol-9mm-slide-drop-01", "pistol-heavy-slide-release-01", "pistol-9mm-mag-detach-01"]);
  const GBOOM = gun(["sniper-50cal-shot-01"]), GBURST = gun(["smg-micro-burst-01"]);
  const shot = (y, t, g, hold) => putf(gunBuf, y, t, g, 0, Math.floor(hold * SR), Math.floor(0.03 * SR));
  console.log(`drummer: ride ${RIDE.length} · snare ${SNARE.length} · brushes ${SWISH.length}+${TAP.length} · kick ${KICK.length}`);
  // a hand: the same bar and hit always land the same way, but no two hits alike
  const hash = (...k) => { let h = 2166136261; for (const x of k) { h ^= Math.floor(x * 977) & 0xffff; h = Math.imul(h, 16777619) >>> 0; } return h / 4294967296; };
  const hand = (bar, k) => (hash(bar, k, 1) - 0.5) * 0.014;            // ±7 ms
  const vel = (bar, k, lo = 0.8, hi = 1.05) => lo + (hi - lo) * hash(bar, k, 2);
  const pick = (arr, bar, k) => arr[Math.floor(hash(bar, k, 3) * arr.length)];
  const on = (bar, beat, frac = 0) => T(bar) + (beat + frac) * BEAT;   // frac: SWING for the off-beat, 1/3 2/3 triplets
  for (let bar = 0; bar < 96; bar++) {
    const phrase = bar % 8, sec = SEC(bar), fin = sec === "finale", verse = sec.startsWith("verse");
    const brk = inBreak(bar), chorusy = !verse && !brk;
    if (POCKET) {
      if (REVEAL) continue;   // reveal: the rubik kit (below) plays the drums
      if (PAIRED) {
        // Keep the half-time backbeat through all eight bars. Change the drum's
        // color at section boundaries while the syllables keep the same pulse.
        const sparse = bar < 4 || brk;
        if (sparse) {
          put(kickBuf, S.kick, on(bar, 0), 0.28);
          put(kickBuf, S.kick, on(bar, 2), 0.17);
        }
        // A light sidestick on "you" answers the kick on "for".
        if (phrase === 3 && STICK.length) putf(backBuf, STICK[0], on(bar, 0, 0.5),
          sparse ? 0.14 : 0.21, 0, Math.round(0.06 * SR), Math.round(0.025 * SR));
        if (REVEAL && !sparse && !sungBar(bar) && phrase === 7 && TOMS.length)   // a fill round the toms into each phrase
          [[2, 2 / 3], [3, 0], [3, 1 / 3], [3, 2 / 3]].forEach(([beat, frac], i) =>
            put(backBuf, TOMS[Math.min(TOMS.length - 1, i)], on(bar, beat, frac) + hand(bar, 500 + i), 0.5 + 0.12 * i));
        const drum = sparse || bar < 24 || verse ? STICK : SNARE;
        // reveal: from bar 8 the oldvox stack carries 2 & 4, so the lone slap stays only in the sparse bars
        if (drum.length && !(REVEAL && bar >= STACK_FROM && !brk)) putf(backBuf, pick(drum, bar % 2, 2), on(bar, 2),
          sparse ? 0.30 : verse ? 0.54 : 0.70, 0, Math.round(0.12 * SR), Math.round(0.04 * SR));
        continue;
      }
      if (bar < 8 || brk) continue;
      const chorus = sec.startsWith("chorus") || fin;
      // A short stick in the verse, a snare body in the hook. The floor
      // tom takes the pickup into each chorus in place of a cymbal swell.
      const drum = chorus ? SNARE : STICK;
      for (const beat of [1, 3]) {
        if (!drum.length) continue;
        putf(backBuf, pick(drum, bar, beat), on(bar, beat) + 0.009,
          chorus ? 0.84 : 0.60, 0, Math.round(SR * 0.125), Math.round(SR * 0.044));
      }
      if ((bar === 23 || bar === 55) && TOMS.length)
        put(backBuf, TOMS.at(-1), on(bar, 3, 0.5), 0.65);
      // A closed foot sound answers the last sung hook every other bar.
      if (fin && bar % 2 === 1 && PEDAL.length)
        putf(openBuf, PEDAL[0], on(bar, 3, 0.5), 0.16, 0, Math.round(SR * 0.055), Math.round(SR * 0.025));
      continue;
    }
    // RIDE: spang-a-lang, and each bar leaves a note out or adds one
    if (!QUIET("hat", bar) && !brk && RIDE.length) for (let beat = 0; beat < 4; beat++) {
      const k = beat * 10;
      if (!(hash(bar, k, 4) < 0.08 && beat % 2 === 0)) {          // now and then a downbeat is left to ring
        const bell = beat === 0 && phrase === 0 && BELL.length;
        put(hatBuf, bell ? pick(BELL, bar, k) : pick(RIDE, bar, k), on(bar, beat) + hand(bar, k), (beat % 2 ? 0.55 : 0.42) * vel(bar, k) * (fin ? 1.15 : 1));
      }
      const skip = beat % 2 === 1 ? hash(bar, k + 1, 5) > 0.12 : hash(bar, k + 1, 5) > 0.78;
      if (skip) put(hatBuf, pick(RIDE, bar, k + 1), on(bar, beat, SWING) + hand(bar, k + 1), 0.3 * vel(bar, k + 1, 0.7, 1));
    }
    // the hat's foot on two and four, sometimes with its own swung pickup
    if (!QUIET("hat", bar) && PEDAL.length) for (const beat of [1, 3]) {
      put(openBuf, pick(PEDAL, bar, 50 + beat), on(bar, beat) + hand(bar, 50 + beat), 0.45 * vel(bar, 50 + beat));
      if (hash(bar, 60 + beat, 6) > 0.7) put(openBuf, pick(PEDAL, bar, 60 + beat), on(bar, beat - 1, SWING) + hand(bar, 60 + beat), 0.2);
    }
    // BRUSHES: swirl, two, three — a sweep on every beat, taps on the triplet's 2 and 3
    if (!QUIET("hat", bar) && SWISH.length) for (let beat = 0; beat < 4; beat++) {
      const k = 100 + beat * 3, g = (verse ? 0.75 : brk ? 0.9 : 0.5) * vel(bar, k);
      putf(brushBuf, pick(SWISH, bar, k), on(bar, beat) + hand(bar, k) - 0.03, 0.32 * g,
        Math.floor(0.05 * SR), Math.floor(0.95 * BEAT * SR), Math.floor(0.3 * BEAT * SR));
      if (hash(bar, k + 1, 7) > 0.15) put(brushBuf, pick(TAP, bar, k + 1), on(bar, beat, 1 / 3) + hand(bar, k + 1), 0.35 * g);
      put(brushBuf, pick(TAP, bar, k + 2), on(bar, beat, 2 / 3) + hand(bar, k + 2), (beat % 2 ? 0.6 : 0.45) * g);
    }
    // BACKBEAT: laid back; verses on the sidestick, the rest on the snare (with the clap for the floor)
    if (!QUIET("back", bar) && !brk) for (const beat of [1, 3]) {
      const k = 200 + beat, t = on(bar, beat) + 0.006 + hand(bar, k);
      if (verse && STICK.length) put(backBuf, pick(STICK, bar, k), t, 0.75 * vel(bar, k));
      else if (SNARE.length) {
        put(backBuf, pick(SNARE, bar, k), t, 0.9 * vel(bar, k));
        put(backBuf, CLAP, t + 0.004, chorusy ? 1.6 : 0);
        if (fin) put(backBuf, CLAP2, t + 0.009, 1.3);
      }
    }
    // GHOSTS: two to four soft snares on the swung off-beats and triplets, never the same bar twice
    if (!QUIET("back", bar) && GHOST.length) {
      const slots = [[0, SWING], [1, 2 / 3], [2, SWING], [2, 1 / 3], [3, 2 / 3], [0, 2 / 3], [1, SWING], [3, SWING]];
      const n = 2 + Math.floor(hash(bar, 300, 8) * 3);
      for (let i = 0; i < n; i++) {
        const [beat, frac] = slots[Math.floor(hash(bar, 301 + i, 9) * slots.length)];
        put(backBuf, pick(GHOST, bar, 310 + i), on(bar, beat, frac) + hand(bar, 310 + i), 0.22 * vel(bar, 310 + i, 0.6, 1));
      }
    }
    // the real kick under the bang, and a swung pickup into the next bar at the turns
    if (!QUIET("kick", bar) && !brk && KICK.length) {
      for (let beat = 0; beat < 4; beat++) put(kickBuf, pick(KICK, bar, 400 + beat), on(bar, beat) + hand(bar, 400 + beat) * 0.4, 0.55 * vel(bar, 400 + beat, 0.9, 1));
      if (phrase === 3 || phrase === 7) put(kickBuf, BANG, on(bar, 3, SWING) + hand(bar, 410), 0.42);
    }
    // GUNS: the M4 under the backbeat outside the verses, the Glock on a ghost, slides and magazines on
    // the swung off-beats, the .50 on the one at the doors, a burst into each turn
    if (!brk && !QUIET("back", bar)) {
      if (!verse && GSHOT.length) for (const beat of [1, 3]) shot(pick(GSHOT, bar, 600 + beat), on(bar, beat) + 0.006 + hand(bar, 600 + beat), 0.2 * vel(bar, 600 + beat), 0.12);
      if (GLOCK.length && hash(bar, 610, 11) > 0.35) shot(pick(GLOCK, bar, 611), on(bar, Math.floor(hash(bar, 612, 12) * 4), SWING) + hand(bar, 611), 0.09, 0.09);
      if (GCLICK.length) for (let beat = 0; beat < 4; beat++) if (hash(bar, 620 + beat, 13) > 0.45)
        shot(pick(GCLICK, bar, 620 + beat), on(bar, beat, SWING) + hand(bar, 620 + beat), 0.14 * vel(bar, 620 + beat), 0.06);
      if (phrase === 0 && GBOOM.length && !QUIET("kick", bar)) shot(GBOOM[0], on(bar, 0), 0.22, 0.16);
      if (phrase === 7 && GBURST.length) shot(GBURST[0], on(bar, 3, 1 / 3) + hand(bar, 630), 0.12, 0.25);
    }
    // FILLS: the last beat of a phrase rolls round the toms in triplets
    if (phrase === 7 && !QUIET("back", bar) && TOMS.length)
      [[3, 0], [3, 1 / 3], [3, 2 / 3]].forEach(([beat, frac], i) =>
        put(backBuf, TOMS[Math.min(TOMS.length - 1, i + (hash(bar, 500, 10) > 0.5 ? 1 : 0))], on(bar, beat, frac) + hand(bar, 500 + i), 0.55 + 0.15 * i));
  }
  for (const door of (REVEAL ? [8, 24, 76] : [8, 24, 40, 56, 76])) if ((!POCKET || REVEAL) && CRASH.length) put(crashBuf, CRASH[door % CRASH.length], T(door) + 0.004, 0.5);
}

// ── --reveal: THE RUBIK KIT (pop/imab/bin/rubik.mjs; @jeffrey 2026-12-04: "every bar is
// like a different rubik's cube puzzle for the ear … as opposed to just this super
// repetitive dance trick", growing "from a 4/4 dance beat into a kicking rock beat by the
// end"). Each bar twists the last (rotate a row, swap rows, turn a face, mirror a half,
// swing a row) and every eighth bar solves home; arc(bar) carries the kit voice by voice
// from the dance samples to the rock kit. Every cube kick brings the 52 Hz thump, the
// bang and its own pump duck ─────────────────────────────────────────────
if (REVEAL) {
  const ROOT = resolve(HERE, "../../..");
  const RBUS = { kick: kickBuf, back: backBuf, hat: hatBuf, open: openBuf, brush: brushBuf, crash: crashBuf };
  const RTRIM = { back: 1.6, kick: 1.0, ghost: 1.2, rim: 1.0 };
  const thump = (() => {
    const n = Math.floor(0.24 * SR), th = new Float32Array(n);
    for (let j = 0; j < n; j++) { const t = j / SR; th[j] = Math.sin(2 * Math.PI * 52 * t - 0.6 * Math.exp(-t / 0.02)) * Math.min(t / 0.004, 1) * Math.exp(-t / 0.085); }
    return th;
  })();
  const rsmp = new Map();
  const rload = (h) => {
    const key = h.sample + (h.dark ? "|d" : "");
    if (!rsmp.has(key)) {
      const y = readF32(resolve(ROOT, h.sample));
      let pk = 1e-9; for (const v of y) pk = Math.max(pk, Math.abs(v));
      const z = y.map((v) => v / pk);
      // (@jeffrey 2026-12-06: "make sure hats around the last verse around 1:33 dont feel like
      // glitchy pops"): a third of the cymbal bus's energy sat under 300 Hz — stick thump and
      // the room under the ride — so each sparse hit read as a pop. The cymbals lose it.
      rsmp.set(key, h.dark ? darken(z) : POP && (h.bus === "hat" || h.bus === "open") ? thin(z) : z);
    }
    return rsmp.get(key);
  };
  const thin = (z) => { const k = 1 - Math.exp(-2 * Math.PI * 450 / SR), o = new Float32Array(z.length); let l1 = 0, l2 = 0; for (let i = 0; i < z.length; i++) { l1 += k * (z[i] - l1); const v = z[i] - l1; l2 += k * (v - l2); o[i] = v - l2; } return o; };
  let hits = 0;
  // …and through the last verse's first four bars the twisted hat row gives way to a ride
  // played smooth: straight eighths from the third beat of bar 85, the beats a little
  // stronger, growing to bar 88 where the puzzle takes the cymbals back
  if (SMOOTH) {
    arriveBypass = true;
    for (let e = 0, t0 = T(85) + 2 * BEAT; t0 + e * BEAT / 2 < T(88) - 0.01; e++) {
      const t = t0 + e * BEAT / 2, y = rload({ sample: `pop/gundrum/assets/rockkit/rock-ride-bow-v2-0${1 + (e % 2)}.wav`, bus: "hat" });
      putf(hatBuf, y, t + 0.004, (e % 2 ? 0.2 : 0.3) * (0.6 + 0.4 * e / 20), 0, Math.round(0.6 * SR), Math.round(0.05 * SR));
    }
    arriveBypass = false;
  }
  // the break's roll: bar 75 in sixteenths, quiet to everyone, into the finale
  if (REVEAL) for (let k = 0; k < 16; k++) {
    const y = clap({ force: Math.round((0.3 + 0.9 * (k / 15) ** 1.5) * 20) / 20, hands: 2 + 2 * k, seed: 750 + k });
    putf(RBUS.clap ?? backBuf, y, T(75) + k * BEAT / 4, 0.8 + 0.4 * (k / 15), 0, y.length, Math.round(0.03 * SR));
  }
  // dnbBar: a two-step break in sixteenths. The snare never leaves 2 and 4 and the kick
  // never leaves 1, so the count is always there; what moves is the second kick — on the
  // "&" of 3, where the sub already plays — with a pickup kick on odd bars, ghost snares
  // dragging into the backbeats, and closed hats on every sixteenth, the eighths leaning.
  // Every fourth bar turns round (a doubled kick, the ghosts crowding in), and the eighth
  // bar rolls the snare up into chorus 1.
  const dnbBar = (bar) => {
    const k = bar - 16, turn = k % 4 === 3, last = bar === 23, RKP = "pop/gundrum/assets/rockkit/rock-", RLP = "pop/imab/samples/real/";
    // (@jeffrey 2026-12-06: "not be SOOOO extreme of a shift"): the first bar is a hinge —
    // the four on the floor carries on under the break's snare and hats, no ghosts yet, the
    // hats at two thirds — and the ghosts come in light through the second
    const KICK = k === 0 ? [0, 4, 8, 12] : last ? [0, 10] : turn ? [0, 2, 10, 11] : k % 2 ? [0, 3, 10] : [0, 10];
    const GHOST = k === 0 ? [] : last ? [7] : turn ? [7, 9, 14, 15] : k % 2 ? [7, 14] : [7, 15];
    const lift = k === 0 ? 0.65 : k === 1 ? 0.8 : 0.85 + 0.15 * k / 7;
    for (let s16 = 0; s16 < 16; s16++) {
      const t = T(bar) + s16 * BEAT / 4, dv = dyn(bar, s16 / 4, "drums");
      putf(hatBuf, rload({ sample: `${RLP}hat-closed.wav`, bus: "hat" }), t, (s16 % 4 === 0 ? 0.3 : s16 % 2 === 0 ? 0.24 : 0.13) * lift, 0, Math.round(0.09 * SR), Math.round(0.03 * SR));
      if (s16 === 6 && k % 2 === 0) putf(openBuf, rload({ sample: `${RLP}hat-open.wav`, bus: "open" }), t, 0.26 * lift, 0, Math.round(0.2 * SR), Math.round(0.04 * SR));
      if (KICK.includes(s16)) {
        const g = s16 === 0 ? 1 : 0.85;
        putf(kickBuf, rload({ sample: `${RLP}kick.wav` }), t, 0.95 * g * dv, 0, Math.round(0.4 * SR), Math.round(0.03 * SR));
        put(kickBuf, thump, t, 0.8 * g);
        if (BANG) put(kickBuf, BANG, t, 0.65 * g);
        if (!JS) SCORE.push(`duck ${t.toFixed(4)} ${duckDepth(t).toFixed(3)} ${DUCK_TAU}`);
      }
      if (last && s16 >= 8) { putf(backBuf, rload({ sample: `${RLP}snare.wav`, dark: true }), t, (0.35 + 0.1 * (s16 - 8)) * dv, 0, Math.round(0.2 * SR), Math.round(0.03 * SR)); continue; }
      if (s16 === 4 || s16 === 12) putf(backBuf, rload({ sample: `${RLP}snare.wav`, dark: true }), t + 0.012 * BEAT, 1.25 * dv * lift, 0, Math.round(0.32 * SR), Math.round(0.03 * SR));
      else if (GHOST.includes(s16)) putf(backBuf, rload({ sample: `${RKP}snare-ghost-0${1 + (s16 % 3)}.wav`, dark: true }), t, 0.3 * lift, 0, Math.round(0.18 * SR), Math.round(0.03 * SR));
    }
  };
  // THE DJ'S PULSE (@jeffrey 2026-12-06: "draw a rhythmic bpm throughline through the whole
  // track so we can ensure it's highly DJ'able"; --no-pulse takes it out). The record opened
  // on twelve bars of piano and ended on six with almost no low end on the beat, so there
  // was nothing to beatmatch on the way in or out. Now a felt kick — a G1 sine with a soft
  // knock, no click — sits on every beat of the intro, growing from barely there to just
  // under the drop's kick, and on every beat of the bedroom from bar 94, falling away to
  // the end. It plays under the hammering, not over it.
  if (REVEAL && !process.argv.includes("--no-pulse")) {
    const n = Math.round(0.32 * SR), heart = new Float32Array(n);
    for (let j = 0; j < n; j++) { const t = j / SR; heart[j] = Math.sin(2 * Math.PI * (49 * t + 0.6 * (1 - Math.exp(-t / 0.012)))) * Math.min(1, t / 0.006) * Math.exp(-t / 0.11); }
    const INTRO = [100, 101, 102, 103, 0, 1, 2, 3, 4, 5, 6, 7];
    INTRO.forEach((bar, i) => { for (let b = 0; b < 4; b++) put(bar >= 100 ? rockBuf : kickBuf, heart,   /* bars 100-103 sit past the bedroom gate on the score's clock: only kept buses pass */ T(bar) + b * BEAT, (0.22 + 0.33 * ((i + b / 4) / 12) ** 1.3) * (b % 2 ? 0.85 : 1)); });
    for (let bar = 94; bar < 98; bar++) for (let b = 0; b < 4; b++) put(rockBuf, heart, T(bar) + b * BEAT, 0.5 * Math.max(0.15, 1 - (bar - 94 + b / 4) / 4.5) * (b % 2 ? 0.85 : 1));
    console.log("pulse: a felt kick on every beat of the intro and the bedroom");
  }
  for (let bar = 8; bar < BEDROOM_FROM; bar++) {        // the bedroom has no drums
    if (DNB && bar >= 16 && bar < 24) { dnbBar(bar); continue; }
    for (const h of rubikBar(bar, { backbeat: arc(bar) >= 0.3 })) {
      const t = T(bar) + h.beat * BEAT;
      const buf = h.bus === "shakl" ? (Math.round(h.beat * 4) % 2 ? shakL : shakR) : RBUS[h.bus];
      if (!buf) continue;
      if (SMOOTH && bar >= 84 && bar < 88 && (h.bus === "hat" || h.bus === "open")) continue;   // the smooth ride has these bars
      if (CYMBALS && bar >= 16 && bar < 20 && (h.bus === "hat" || h.bus === "open" || h.bus === "shakl")) continue;   // the cymbal solo has these
      const dv = dyn(bar, h.beat, "drums");
      if (REVEAL && /clap/.test(h.sample || "")) {
        // the clap is simulated (clapsim.mjs): how hard from the dynamics, how many people
        // from where we are in the song
        // THE CLAP'S STORY (@jeffrey 2026-12-04: "can our clap be less repetitive … and evolve
        // and change and have its own story?"). Every clap is its own (its own seed, its force
        // a little off), and the clapping changes as the song goes:
        //   the drop (8-15)     one person, dry; by bar 12 they flam (a second hand a hair late)
        //   the call (16-23)    a friend joins, and every other bar one of them can't wait —
        //                       a pickup clap on the last sixteenth
        //   chorus 1 (24-31)    the room claps; bar 27 and 31 they clap in triplets into the next
        //   the break (72-75)   they lose it — only every other backbeat — then bar 75 a roll,
        //                       sixteenths growing, into the finale
        //   the finale (76-83)  everyone, and an answer: half the room claps the "and" after
        //                       the backbeat, call and response
        const step = Math.round(h.beat * 4), hum = 0.9 + 0.2 * ((Math.sin((bar * 16 + step) * 78.233) * 43758.5453) % 1 + 1) % 1;
        const one = (at, force, hands, seed, g = 1) => {
          const y = clap({ force: Math.max(0.15, Math.min(1.3, Math.round(force * 20) / 20)), hands, seed });
          putf(buf, y, at, 1.1 * g * h.gain * (RTRIM[h.voice] ?? 1), 0, y.length, Math.round(0.03 * SR));
          hits++;
        };
        const f0 = Math.min(1.3, dv) * hum, seed = bar * 16 + step;
        if (bar >= 72 && bar < 75 && (bar + step / 4) % 2 >= 1) continue;   // the break: they lose it
        one(t, f0, handsAt(bar), seed);
        if (bar >= 12 && bar < 16) one(t + 0.018, f0 * 0.7, 1, seed + 7, 0.6);   // the flam
        if (bar >= 16 && bar < 24 && bar % 2 && step >= 12) one(T(bar + 1) - BEAT / 4, f0 * 0.55, 1, seed + 3, 0.5);   // the pickup
        if ((bar === 27 || bar === 31) && step >= 12) for (const k of [1, 2]) one(t + k * BEAT / 3, f0 * (0.7 + 0.15 * k), handsAt(bar), seed + k, 0.8);   // triplets
        if (bar >= 76 && bar < 84) one(t + BEAT / 2, f0 * 0.75, 16, seed + 11, 0.65);   // the answer
        continue;
      }
      putf(buf, rload(h), t, h.gain * dv * (RTRIM[h.voice] ?? 1), 0, Math.round((h.hold ?? 1) * SR), Math.round(0.03 * SR));
      if (h.voice === "kick") {
        put(kickBuf, thump, t, 0.85 * h.gain);
        if (BANG) put(kickBuf, BANG, t, 0.7 * h.gain);
        if (!JS) SCORE.push(`duck ${t.toFixed(4)} ${duckDepth(t).toFixed(3)} ${DUCK_TAU}`);
      }
      hits++;
    }
  }
  // THE MARCH'S PULSE (@jeffrey 2026-12-04: percussion "introduced sooner" — then "the hat
  // showing up with piano is weird … i'd prefer maybe the kick, or like a wub wub bass … or
  // like quiet clap"). Under the march's last four bars: a soft kick on 1 and 3, a quiet clap
  // on 2 and 4 from bar 6, and a wub bass on the chord root, its filter wobbling in eighths,
  // all growing into the drop
  {
    const clapH = { sample: "pop/imab/samples/real/clap.wav", dark: true };
    for (let bar = 4; bar < 8; bar++) {
      const grow = (x) => 0.35 + 0.65 * ((bar - 4 + x / 4) / 4);
      for (const b of [0, 2]) put(kickBuf, thump, T(bar) + b * BEAT, 0.55 * grow(b));
      // (@jeffrey 2026-12-05: "around 0:21 when the hats come in its a little startling … maybe
      // they dont need to come in early?"): what read as hats were these claps — the only bright
      // thing before the drop — so under POP they wait for the drop; --early-claps brings them back
      if (bar >= 6 && (!POP || process.argv.includes("--early-claps"))) for (const b of [1, 3]) {
        const y = clap({ force: Math.round((0.35 + 0.4 * grow(b)) * 20) / 20, hands: 1, seed: b });
        putf(backBuf, y, T(bar) + b * BEAT, 0.45, 0, y.length, Math.round(0.03 * SR));
      }
      // the wub: a saw an octave under the root, through a resonant low-pass whose
      // cutoff swings 90 Hz ↔ 900 Hz twice a beat
      const f = 440 * 2 ** ((BASSM[chord(bar)] - 12 - 69) / 12), n = Math.round(BAR * SR), y = new Float32Array(n);
      let ph = 0, lp1 = 0, lp2 = 0;
      for (let i = 0; i < n; i++) {
        ph += f / SR; ph -= Math.floor(ph);
        const saw = 2 * ph - 1, beatPos = (i / SR) / BEAT;
        const lfo = 0.5 - 0.5 * Math.cos(2 * Math.PI * beatPos * 2);
        const fc = 90 * 10 ** lfo, k = 1 - Math.exp(-2 * Math.PI * fc / SR);
        lp1 += k * (saw - lp1 + 0.6 * (lp1 - lp2)); lp2 += k * (lp1 - lp2);
        y[i] = Math.tanh(1.6 * lp2) * Math.min(1, i / (0.005 * SR)) * Math.min(1, (n - i) / (0.01 * SR));
      }
      putf(bassBuf, y, T(bar), 0.5 * grow(2), 0, n, 0);
    }
  }
  // THE BREAKS: rock fills at the turns of the end — beats 2-4 of the bar run snare →
  // high tom → floor tom in sixteenths, swelling, the crash waiting on the next downbeat.
  // Bar 83's fill runs into the stop before the room choir; 91's hands it to the bedroom.
  {
    const RKD = "pop/gundrum/assets/rockkit/rock-";
    const kit = { snare: ["snare-v2-01", "snare-v2-02", "snare-v2-03"], hi: ["tom-high-v1-01-room", "tom-high-v1-02-room"], lo: ["tom-floor-v2-01-room", "tom-floor-v2-02-room"] };
    for (const bar of [79, 83, 87, 91]) {
      const stop = bar === 83 ? 3 : 4;                        // bar 83 leaves its last beat to the stop
      for (let k = 0; k < (stop - 1) * 4; k++) {
        const beat = 1 + k / 4, part = beat < 2 ? "snare" : beat < 3 ? "hi" : "lo";
        const h = { sample: `${RKD}${kit[part][k % kit[part].length]}.wav`, dark: true };
        const g = (0.45 + 0.6 * k / ((stop - 1) * 4)) * (k % 4 === 0 ? 1.15 : 0.9) * dyn(bar, beat, "drums");
        putf(backBuf, rload(h), T(bar) + beat * BEAT + (((bar * 73 + k * 151) % 97) / 97 - 0.5) * 0.008, g, 0, Math.round(0.4 * SR), Math.round(0.03 * SR));
      }
    }
  }
  // THE BREAK BUILDS (@jeffrey 2026-12-04: "the butter build up shouldn't be so empty"):
  // under the butters into the finale, a rock snare roll that tightens bar by bar —
  // quarters, eighths, sixteenths, then thirty-seconds to the stop — the kick joining on
  // the quarters for the last two bars, everything swelling
  {
    const RKD = "pop/gundrum/assets/rockkit/rock-snare-v2-0";
    for (let bar = 72; bar < 76; bar++) {
      const step = [1, 0.5, 0.25, 0.125][bar - 72], end = bar === 75 ? 3 : 4;
      for (let b = 0, k = 0; b < end - 1e-6; b += step, k++) {
        const x = (bar - 72 + b / 4) / 4, h = { sample: `${RKD}${1 + (k % 4)}.wav`, dark: true };
        putf(backBuf, rload(h), T(bar) + b * BEAT, (0.3 + 0.8 * x) * (b % 1 === 0 ? 1.1 : 0.85), 0, Math.round(0.3 * SR), Math.round(0.02 * SR));
      }
      if (bar >= 74) for (let b = 0; b < end; b++) { put(kickBuf, thump, T(bar) + b * BEAT, 0.8); if (BANG) put(kickBuf, BANG, T(bar) + b * BEAT, 0.6); }
    }
  }
  // THE CLUB (@jeffrey 2026-12-04: "the last few big bars should have drum and bass breaks
  // in the drums, or like techno club drums, acid bass"). Under the room choir, bars 84-87
  // are drum and bass — the kick on 1 and the "and" of 3, the snare on 2 and 4, ghost
  // snares rolling between, sixteenth hats — and bars 88-91 go techno: four on the floor,
  // open hats on the offbeats, a room of claps on 2 and 4. Under all eight an acid line:
  // a saw in sixteenths through a squelching resonant filter, accents opening it wide,
  // slides between notes, walking the chord roots
  if (REVEAL) {
    const RK = "pop/gundrum/assets/rockkit/rock-";
    const smp = (name) => rload({ sample: `${RK}${name}.wav` });
    for (let bar = 84; bar < 92; bar++) {
      // one layer at a time (@jeffrey: "the acid bass and other arrangements at the end could
      // be more introduced slowly, rather than big wall shifts"): drum and bass starts as
      // hats, the kick joins, then the snare, then the ghosts; techno starts on the kick,
      // then the open hats, then a few hands clapping, then the room
      const layer = bar - (bar < 88 ? 84 : 88), ramp = bar < 88 ? 0.55 + 0.15 * layer : 0.7 + 0.1 * layer;
      const dv = (s) => ramp * dyn(bar, s / 4, "drums");
      for (let s = 0; s < 16; s++) {
        const t = T(bar) + s * BEAT / 4;
        if (bar < 88) {
          if ((s === 0 && layer >= 1) || (s === 10 && layer >= 2)) { put(kickBuf, thump, t, 0.9 * dv(s)); putf(kickBuf, smp(`kick-v2-0${1 + (s % 3)}`), t, 0.7 * dv(s), 0, Math.round(0.4 * SR), Math.round(0.02 * SR)); }
          if ((s === 4 || s === 12) && layer >= 2) putf(backBuf, smp(`snare-v2-0${1 + ((bar + s) % 4)}`), t, 1.0 * dv(s), 0, Math.round(0.4 * SR), Math.round(0.02 * SR));
          if ([7, 9, 14, 15].includes(s) && layer >= 3) putf(backBuf, smp(`snare-ghost-01`), t, 0.35 * dv(s), 0, Math.round(0.2 * SR), Math.round(0.02 * SR));
          putf(hatBuf, smp(`hat-closed-tip-0${1 + (s % 2)}`), t, (s % 2 ? 0.25 : 0.4) * dv(s), 0, Math.round(0.12 * SR), Math.round(0.01 * SR));
        } else {
          if (s % 4 === 0) { put(kickBuf, thump, t, 1.0 * dv(s)); if (BANG) put(kickBuf, BANG, t, 0.6); }
          if (s % 4 === 2 && layer >= 1) putf(openBuf, smp(`hat-open-0${1 + (s % 8 === 2 ? 0 : 1)}`), t, 0.45 * dv(s), 0, Math.round(0.2 * SR), Math.round(0.03 * SR));
          if ((s === 4 || s === 12) && layer >= 2) { const y = clap({ force: 0.8 + 0.15 * layer, hands: layer >= 3 ? 32 : 8, seed: s }); putf(backBuf, y, t, 0.9, 0, y.length, Math.round(0.03 * SR)); }
        }
      }
    }
    // the acid line
    const ACID = [0, 0, 12, 0, 7, 0, 12, 10, 0, 0, 12, 3, 7, 0, 15, 12], ACC = [1, 0, 0, 1, 0, 0, 1, 0, 1, 0, 0, 1, 0, 1, 0, 0], SLIDE = [0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 1, 0];
    const n = Math.round(8 * BAR * SR), y = new Float32Array(n);
    let ph = 0, f = 55, lp = 0, bp = 0, env = 0;
    for (let i = 0; i < n; i++) {
      const tb = i / SR, bar = 84 + Math.floor(tb / BAR), s = Math.floor((tb % BAR) / (BEAT / 4)), into = (tb % (BEAT / 4)) / (BEAT / 4);
      const root = BASSM[chord(bar)] - 12 + ACID[s], target = 440 * 2 ** ((root - 69) / 12);
      f += (target - f) * (SLIDE[(s + 15) % 16] ? 0.0015 : 0.05);
      ph += f / SR; if (ph > 1) ph -= 1;
      if (into < 1 / SR / (BEAT / 4) * 2) env = ACC[s] ? 1 : 0.6;
      env *= Math.exp(-1 / ((ACC[s] ? 0.09 : 0.05) * SR));
      const swell = (tb / (8 * BAR));
      const cut = Math.min(0.9, (180 + (500 + 3500 * swell) * env + 200 * swell) * 2 * Math.PI / SR * 1.2), q = 0.12;
      const hp = (2 * ph - 1) - lp - q * bp;
      bp += cut * hp; lp += cut * bp;
      const gate = into < 0.85 || SLIDE[s] ? 1 : Math.max(0, 1 - (into - 0.85) / 0.15);
      y[i] = Math.tanh(1.8 * lp) * gate * 0.6 * Math.min(1, swell / 0.5) ** 1.5;   // fades in over four bars
    }
    putf(acidBuf, y, T(84), 0.8, Math.round(0.01 * SR), n, Math.round(0.3 * SR));
  }
  // THE POWER CHORDS (@jeffrey 2026-12-04: "at 1:29 some power saw or electric power guitar
  // chords"): a circular saw spins up through bar 81, then two bars of power chords on the
  // chord's root (root, fifth, octave: plucked Karplus-Strong strings, driven hard, through
  // a small cab), palm-muted eighths with the downbeats let ring — doubled, a take each side
  if (REVEAL) {
    const ROOTG = { Am: 45, F: 41, G: 43, C: 48, Dm: 50 };
    const pluck = (m, dur, mute, seed) => {
      const f = 440 * 2 ** ((m - 69) / 12), N = Math.round(SR / f), line = new Float32Array(N), n = Math.round(dur * SR), y = new Float32Array(n);
      let sd = seed; for (let i = 0; i < N; i++) { sd = (sd * 1103515245 + 12345) & 0x7fffffff; line[i] = sd / 0x3fffffff - 1; }
      const loss = mute ? 0.9 : 0.996; let prev = 0;
      for (let i = 0; i < n; i++) { const k = i % N, v = line[k]; const nv = loss * 0.5 * (v + prev); prev = v; line[k] = nv; y[i] = v; }
      return y;
    };
    for (const [side, buf, seed, lag] of [[0, guitL, 11, 0], [1, guitR, 29, 0.012]]) {
      const n = Math.round(2.2 * BAR * SR), g = new Float32Array(n);
      for (let bar = 82; bar < 84; bar++) for (let e8 = 0; e8 < 8; e8++) {
        if (bar === 83 && e8 >= 3) continue;   // out of the way of his "room" (@jeffrey: "the 'room' around 1:30 gets pretty hidden")
        const ring = e8 === 0 || e8 === 6, r = ROOTG[chord(bar)] ?? 45, len = ring ? (e8 === 0 ? 1.4 : 0.9) * BEAT : 0.45 * BEAT;
        const at = (bar - 82) * BAR + e8 * BEAT / 2 + lag + (side ? 0.003 : 0) * e8;
        [r, r + 7, r + 12].forEach((m, s3) => {
          const y = pluck(m, len, !ring, seed + bar * 31 + e8 * 7 + s3), o = Math.round((at + s3 * 0.004) * SR);
          for (let i = 0; i < y.length && o + i < n; i++) g[o + i] += y[i] * Math.min(1, (y.length - i) / (0.01 * SR)) * (ring ? 1 : 0.8);
        });
      }
      let h = 0, l1 = 0, l2 = 0; const kh = 1 - Math.exp(-2 * Math.PI * 90 / SR), kl = 1 - Math.exp(-2 * Math.PI * 4200 / SR);
      for (let i = 0; i < n; i++) { h += kh * (g[i] - h); const d = Math.tanh(7 * (g[i] - h)); l1 += kl * (d - l1); l2 += kl * (l1 - l2); g[i] = l2; }
      putf(buf, g, T(82), 0.42, Math.round(0.003 * SR), n, Math.round(0.08 * SR));
    }
    // HARDCORE (@jeffrey 2026-12-05: "around 1:44 when the big drums come in its too empty
    // feeling, not hardcore heavy enough"): the study read the rock kit arriving alone — the
    // band the same as the bar before it, then gone from bar 92 (the mix 5 dB down with the
    // kit still playing). So the guitars come back with the kit and stay with it to the
    // bedroom: four strings now (the root an octave under, root, fifth, octave), driven
    // harder, a chord let ring with each of the kit's kicks (1, the and of 2, 3) and
    // palm-muted sixteenths galloping between. They hand over on the downbeat of 92 — one
    // chord left ringing — because the first print, chugging on through 93, put his last
    // lines 4-6 dB further under (mixstudy). Under them a driven saw bass on the root in
    // eighths, an octave below the guitars, fading through bar 92.
    if (POP) {
      const HITS = [[0, 1, 0.9], [2, 0, 0.22], [3, 0, 0.22], [4, 0, 0.22], [6, 1, 0.45], [8, 1, 0.9], [10, 0, 0.22], [11, 0, 0.22], [12, 0, 0.22], [14, 0, 0.22], [15, 0, 0.22]];   // [sixteenth, ring, beats]
      for (const [side, buf, seed, lag] of [[0, guitL, 53, 0], [1, guitR, 71, 0.011]]) {
        const n = Math.round(4.6 * BAR * SR), g = new Float32Array(n);
        for (let bar = 90; bar < 93; bar++) {
          const r = ROOTG[chord(bar)] ?? 45, lvl = bar < 92 ? 1 : 0.7;
          for (const [s16, ring, beats] of bar === 92 ? [[0, 1, 6]] : HITS) {   // the last chord rings a bar and a half and tapers (@jeffrey 2026-12-05: "shouldnt chop off they should taper")
            const at = (bar - 90) * BAR + s16 * BEAT / 4 + lag + (side ? 0.002 : 0) * (s16 % 4);
            [r - 12, r, r + 7, r + 12].forEach((m, s3) => {
              const y = pluck(m, beats * BEAT, !ring, seed + bar * 31 + s16 * 7 + s3), o = Math.round((at + s3 * 0.003) * SR);
              for (let i = 0; i < y.length && o + i < n; i++) g[o + i] += y[i] * (bar === 92 ? (1 - i / y.length) ** 1.8 : Math.min(1, (y.length - i) / (0.01 * SR))) * (ring ? 1 : 0.75) * lvl * (s3 ? 1 : 0.8);
            });
          }
        }
        let h = 0, l1 = 0, l2 = 0; const kh = 1 - Math.exp(-2 * Math.PI * 70 / SR), kl = 1 - Math.exp(-2 * Math.PI * 4800 / SR);
        for (let i = 0; i < n; i++) { h += kh * (g[i] - h); const d = Math.tanh(11 * (g[i] - h)); l1 += kl * (d - l1); l2 += kl * (l1 - l2); g[i] = l2; }
        putf(buf, g, T(90), 0.5, Math.round(0.002 * SR), n, Math.round(0.5 * SR));
      }
      const n = Math.round(4 * BAR * SR), b = new Float32Array(n);
      let ph = 0, lp = 0;
      const kb = 1 - Math.exp(-2 * Math.PI * 700 / SR);
      for (let i = 0; i < n; i++) {
        const t = i / SR, bar = 90 + Math.floor(t / BAR), into = (t % (BEAT / 2)) / (BEAT / 2);
        const f = 440 * 2 ** (((ROOTG[chord(Math.min(93, bar))] ?? 45) - 12 - 69) / 12);
        ph = (ph + f / SR) % 1;
        const env = Math.min(1, into / 0.02) * (1 - 0.45 * into);
        lp += kb * (Math.tanh(5 * (2 * ph - 1) * env) - lp);
        b[i] = lp * (bar < 92 ? 1 : bar < 93 ? 0.6 * (1 - (t - 2 * BAR) / BAR) : 0);
      }
      putf(bassBuf, b, T(90), 0.3, Math.round(0.002 * SR), n, Math.round(0.05 * SR));
    }
    // the saw, spinning up over the last two beats of bar 81
    const sn = Math.round(2 * BEAT * SR), saw = new Float32Array(sn); let ph = 0, z = 0;
    for (let i = 0; i < sn; i++) { const u = i / sn, f = 40 * (900 / 40) ** (u ** 1.5); ph = (ph + f / SR) % 1; const v = 2 * ph - 1 + 0.25 * (Math.random() * 2 - 1); z += 0.3 * (Math.tanh(3 * v) - z); saw[i] = z * u ** 0.7; }
    putf(guitL, saw, T(81) + 2 * BEAT, 0.3, 0, sn, Math.round(0.02 * SR));
    putf(guitR, saw, T(81) + 2 * BEAT + 0.01, 0.3, 0, sn, Math.round(0.02 * SR));
  }
  // THE ROCK KIT (@jeffrey 2026-12-04: "the rock drums at 1:44 like gundrumbasic had, source
  // those"): the same real miked kit gundrum and bass 2 used — pop/gundrum/assets/rockkit,
  // DRSKit and CrocellKit by the DrumGizmo team (drumgizmo.org), CC BY 4.0, credit in its
  // SOURCES.json — a straight rock beat from bar 90 into the bedroom's grand piano: a
  // crash on 90, kick 1 / the and of 2 / 3, snare 2 and 4, eighth hats, a tom fill into 94
  if (REVEAL) {
    // the cymbals a little lower and phasered, twangy (@jeffrey 2026-12-04: "some of the rock
    // drum cymbals could be a bit lower / phasered so they are a little more twangy, in the
    // last 30 seconds"): hats, crashes and rides slowed to 0.82 and through a 6-stage phaser
    // swept on the song's clock
    const RK = resolve(HERE, "../../gundrum/assets/rockkit"), twangs = new Map();
    const rk = (n, plain = false) => {
      const y = readF32(`${RK}/rock-${n}.wav`);
      if (!/^(hat|crash|ride)/.test(n)) return y;
      const tk = n + (plain ? ":plain" : "");
      if (twangs.has(tk)) return twangs.get(tk);
      const r = 0.82, m = Math.floor(y.length / r), z = new Float32Array(m), st = new Float32Array(12);
      for (let i = 0; i < m; i++) {
        const x = i * r, i0 = Math.floor(x), v = (y[i0] ?? 0) + ((y[i0 + 1] ?? 0) - (y[i0] ?? 0)) * (x - i0);
        const fc = 600 + 2400 * (0.5 + 0.5 * Math.sin(2 * Math.PI * 0.7 * i / SR)), tn = Math.tan(Math.PI * fc / SR), a = (tn - 1) / (tn + 1);
        let s2 = v;
        for (let k = 0; k < 6; k++) { const o = a * s2 + st[2 * k] - a * st[2 * k + 1]; st[2 * k] = s2; st[2 * k + 1] = o; s2 = o; }
        z[i] = plain ? 0.95 * v + 0.12 * s2 : 0.6 * v + 0.6 * s2;
      }
      twangs.set(tk, z);
      return z;
    };
    let rr = 0; const alt = (a, b) => (rr++ % 2 ? a : b);
    // SUPER POWERFUL (@jeffrey 2026-12-04: "the rock drums kick should be SUPER powerful when
    // it comes in, BANG BANG, like 1:42 ish"): under every rock kick a synthesized boom — a
    // beater click, a body dropping 150→48 Hz, a long sub tail, saturated — and the first two
    // kicks of the entry (BANG BANG) twice the size, with a longer tail
    const booms = new Map();
    const boom = (big) => {
      if (booms.has(big)) return booms.get(big);
      const dur = big ? 0.9 : 0.45, n = Math.round(dur * SR), z = new Float32Array(n);
      let ph = 0, sd = 11;
      for (let i = 0; i < n; i++) {
        const t = i / SR, f = 48 + 102 * Math.exp(-t / 0.035);
        ph += 2 * Math.PI * f / SR;
        sd = (sd * 1103515245 + 12345) & 0x7fffffff;
        const click = (sd / 0x3fffffff - 1) * Math.exp(-t / 0.002) * 0.6;
        const body = Math.sin(ph) * Math.exp(-t / (big ? 0.38 : 0.18));
        z[i] = Math.tanh((big ? 3.2 : 2.4) * (body + click)) * Math.min(1, (dur - t) / 0.03);
      }
      booms.set(big, z);
      return z;
    };
    let bang = 0;
    for (let bar = 90; bar < 94; bar++) {
      const fill = bar === 93, v = 0.85 + 0.05 * (bar - 90);
      for (let s16 = 0; s16 < 16; s16 += 2) {
        const t = T(bar) + s16 * BEAT / 4;
        if (fill && s16 >= 8) { put(rockBuf, rk(s16 < 12 ? alt("tom-high-v2-01", "tom-high-v2-02") : alt("tom-floor-v2-01", "tom-floor-v2-02")), t, 0.85); put(rockBuf, rk(s16 < 12 ? "tom-high-v1-01" : "tom-floor-v1-01"), t + BEAT / 4, 0.75); continue; }
        // (@jeffrey 2026-12-05: "1:48-1:50 feels a little too airy flangey hollowed out"): once the
        // guitars leave (bar 92) the phasered hats stood alone over the grand, so there they play nearly plain and lower
        const bare = POP && bar >= 92;
        put(rockBuf, rk(alt("hat-closed-v2-01", "hat-closed-v1-01"), bare), t, (s16 % 4 ? 0.5 : 0.7) * v * (bare ? 0.75 : 1));
        if (s16 === 0 || s16 === 6 || s16 === 8) {
          const big = bang++ < 2;
          put(rockBuf, rk(alt("kick-v2-01", "kick-v2-02")), t, (big ? 1.5 : 1.15) * v);
          put(rockBuf, boom(big), t, big ? 1.3 : 0.95);
          if (POP) put(rockBuf, rk("kick-v2-01-room"), t, (big ? 1.2 : 0.8) * v);   // HARDCORE: the room the kit was miked in, under every hit
        }
        if (s16 === 4 || s16 === 12) {
          put(rockBuf, rk(alt("snare-v2-01", "snare-v2-02")), t, 0.95 * v);
          if (POP) put(rockBuf, rk(alt("snare-v2-01-room", "snare-v2-02-room")), t, 0.9 * v);
        }
      }
      if (bar === 90) put(rockBuf, rk("crash-01"), T(90), 0.9);
    }
    put(rockBuf, rk("crash-02"), T(94), 0.8);
    // THE DRUMS SAY IT (@jeffrey 2026-12-05: "some of the drums could be more interesting
    // around 0:45 and tied with the words"): through the back of the call (bars 19-23) the
    // kit's toms play his syllables — one hit on every sung note, right on its onset: the
    // floor tom for his low C, the high tom for the notes above it, a snare ghost on the
    // passing D — each with a grace note a thirty-second ahead, growing into chorus 1
    if (POP && existsSync(resolve(WORK, "melody.json")) && !process.argv.includes("--no-word-drums")) {
      const tune = JSON.parse(readFileSync(resolve(WORK, "melody.json"), "utf8")), pass0 = T(16) - LEAD_IN;
      let said = 0;
      tune.forEach(([t, nm], k) => {
        const at = pass0 + t;
        if (at < T(DNB ? 22 : 19) - 0.05 || at >= T(24) - 0.1) return;   // DNB: the toms only speak in the last two bars, as the fill
        const lowC = nm === "C3", ghost = nm[0] === "D";
        const smp = ghost ? alt("snare-v2-01", "snare-v2-02") : lowC ? alt("tom-floor-v2-01", "tom-floor-v2-02") : alt("tom-high-v2-01", "tom-high-v2-02");
        const grow = 0.55 + 0.45 * (at - T(19)) / (T(24) - T(19)), g = (ghost ? 0.3 : lowC ? 0.62 : 0.55) * grow;
        put(rockBuf, rk(smp), at - 0.005, g);
        if (!ghost) put(rockBuf, rk(lowC ? "tom-floor-v1-01" : "tom-high-v1-01"), at - BEAT / 8, g * 0.4);
        said++;
      });
      console.log(`word drums: ${said} of his syllables played on the toms, bars 19-23`);
      // THE CYMBALS DANCE ROUND HIM (@jeffrey 2026-12-06: "can we do like a cymbal solo there,
      // to dance around the lyrics", then of a first cut that filled each gap with its own
      // figure: "a bit arhythmic"; --no-cymbals takes it out). Bars 16-19, before the toms
      // take his syllables. Now it is one steady hand: the ride on every eighth, dead on the
      // grid, the beats stronger — and it simply lifts off wherever he sings a note, so the
      // pulse never changes, only who has it. The bell marks the last eighth before each of
      // his notes, an open hat answers on the "&" of 4, and a splash opens it. The puzzle's
      // own hats and shakers sit these four bars out (they were twisted against it).
      if (CYMBALS) {
        const E8 = BEAT / 2, onsets = tune.map(([t]) => pass0 + t), free = [];
        for (let k = 0; k < 4 * 8; k++) { const ts = T(16) + k * E8; free.push(!onsets.some((o) => ts > o - 0.09 && ts < o + 0.13)); }
        let rung = 0;
        put(crashBuf, rk("crash-b-01"), T(16) + E8, 0.3);
        for (let k = 1; k < free.length; k++) {
          if (!free[k]) continue;
          const ts = T(16) + k * E8, onBeat = k % 2 === 0, grow = 0.75 + 0.25 * k / 31;
          if (k % 8 === 7) putf(openBuf, rk(k % 16 === 7 ? "hat-open-01" : "hat-open-02"), ts, 0.3 * grow, 0, Math.round(0.22 * SR), Math.round(0.04 * SR));
          else if (!free[k + 1] && k + 1 < free.length) put(openBuf, rk(k % 4 < 2 ? "ride-bell-01" : "ride-bell-02"), ts, 0.3 * grow);
          else put(hatBuf, rk(onBeat ? "ride-bow-v2-01" : "ride-bow-v2-02"), ts, (onBeat ? 0.32 : 0.22) * grow);
          rung++;
        }
        console.log(`cymbals: ${rung} hits round his notes, bars 16-19`);
      }
    }
  }
  // THE HARMONICA (@jeffrey 2026-12-04: "some harmonica sampled and pitched to be accurate
  // around 1:44 would be cool, when the kids are in"): a real C harmonica (samples/harmonica,
  // CC0, Sadiquecat on Freesound) plays his tune an octave up under the second half of the
  // room choir's verse — each note the "blow 1" C (measured at 258.0 Hz, MIDI 59.76) slowed
  // or sped to the melody's pitch from that measurement, with its breathy start kept, held
  // to the next note
  if (REVEAL) {
    const harp = readF32(resolve(HERE, "../samples/harmonica/harmonica-792605.wav")), on0 = Math.round(0.11 * SR), BASE = 59.76;
    const tune = JSON.parse(readFileSync(resolve(WORK, "melody.json"), "utf8"));
    const NM = { C: 0, D: 2, E: 4, F: 5, G: 7, A: 9, B: 11 }, mid = (n) => 12 * (+n.slice(-1) + 1) + NM[n[0]] + (n[1] === "#" ? 1 : 0);
    const pass0 = T(84) - LEAD_IN;
    tune.forEach(([t, nm], k) => {
      const at = pass0 + t;
      if (at < T(88) - 0.05 || at >= T(92)) return;
      const len = Math.min(1.4, (tune[k + 1]?.[0] ?? t + 1) - t), target = mid(nm) + 12, r = 2 ** ((target - BASE) / 12);
      const n = Math.round(len * SR), y = new Float32Array(n);
      for (let j = 0; j < n; j++) { const x = on0 + j * r, i0 = Math.floor(x); y[j] = ((harp[i0] ?? 0) + ((harp[i0 + 1] ?? 0) - (harp[i0] ?? 0)) * (x - i0)) * Math.min(1, j / 240, (n - j) / 960); }
      putf(harpBuf, y, at, 0.6, 0, n, 0);
    });
  }
  // THE MACHINE STARTS (@jeffrey 2026-12-04: "a big clank we can have, like he got it
  // running, with an air woosh"): on the drop, as Prutti's "NOW!" beeps, an iron lever
  // throws — a clank of metal partials (inharmonic, as a struck plate's are) over a low
  // thud — and the pressure lets go: air hissing in from half a bar before, rising
  // brighter, then a long release after
  if (REVEAL) {
    const n = Math.round(1.6 * SR), ck = new Float32Array(n);
    // POP: the plate's partials moved onto the key (E4 C5 G5 E6 B6 G7 over C2) — still a
    // spread no string would give, but related to everything round it
    const P = POP ? [[329.6, 0.9, 0.25], [523.3, 0.7, 0.18], [784, 0.6, 0.12], [1318.5, 0.45, 0.09], [1975.5, 0.35, 0.06], [3136, 0.25, 0.04], [65.4, 1.1, 0.2]]
      : [[312, 0.9, 0.25], [517, 0.7, 0.18], [811, 0.6, 0.12], [1293, 0.45, 0.09], [1974, 0.35, 0.06], [2873, 0.25, 0.04], [67, 1.1, 0.2]];
    let sd = 77;
    for (let i = 0; i < n; i++) {
      const t = i / SR; let v = 0;
      for (const [f, a, tau] of P) v += a * Math.sin(2 * Math.PI * f * t * (1 + 0.002 * Math.sin(30 * t))) * Math.exp(-t / tau);
      sd = (sd * 1103515245 + 12345) & 0x7fffffff;
      v += (sd / 0x3fffffff - 1) * 0.8 * Math.exp(-t / 0.01);
      ck[i] = Math.tanh(1.5 * v) * 0.6;
    }
    putf(clankBuf, ck, T(8) - 0.005, 0.7, 0, n, Math.round(0.3 * SR));
    const w0 = T(8) - BAR / 2, wn = Math.round((BAR / 2 + 1.6) * SR), wh = new Float32Array(wn);
    let l1 = 0, l2 = 0;
    for (let i = 0; i < wn; i++) {
      const t = i / SR, pre = BAR / 2, u = t < pre ? t / pre : 1 - (t - pre) / 1.6;
      sd = (sd * 1103515245 + 12345) & 0x7fffffff;
      const x = sd / 0x3fffffff - 1, fc = t < pre ? 300 + 5000 * u * u : 6000 * Math.max(0.05, u), k = 1 - Math.exp(-2 * Math.PI * fc / SR);
      l1 += k * (x - l1); l2 += k * (l1 - l2);
      wh[i] = (x - l2) * 0.35 * (t < pre ? u ** 2 : u ** 1.5);
    }
    putf(heyBuf, wh, w0, 0.6, 0, wn, Math.round(0.1 * SR));
  }
  // ZAPPED BACK ALIVE (@jeffrey 2026-12-04: "a scream take around 0:55 … so it sounds very
  // extreme, like jeffrey is being zapped back alive"): out of the modem handshake into
  // chorus 1, his scream (jeffrey-pvc, bin/screams.mjs shout "zap") with the current
  // through it — ring-modulated at mains hum and its buzz, crushed, its pitch dragged up as
  // the charge builds — over an arc of electric crackle, cut dead on the downbeat
  // (gone 2026-12-04: the wake-up — his sentence and its glitch — has the bars before chorus 1)
  if (REVEAL && process.argv.includes("--zap")) {
    const { shoutPath } = await import("./screams.mjs");
    const raw = readF32(shoutPath("zap")), len = Math.min(raw.length, Math.round(1.9 * SR)), z = new Float32Array(len);
    let sd = 5, ph = 0;
    for (let i = 0; i < len; i++) {
      const t = i / SR, u = i / len, r = 0.85 + 0.35 * u, x = i * r, i0 = Math.floor(x), v = (raw[i0] ?? 0) + ((raw[i0 + 1] ?? 0) - (raw[i0] ?? 0)) * (x - i0);
      ph += (60 + 240 * u) / SR;
      const buzz = 0.55 + 0.45 * Math.sign(Math.sin(2 * Math.PI * ph)), q = 2 ** (9 - 4 * u);
      sd = (sd * 1103515245 + 12345) & 0x7fffffff;
      const arc = (sd % 1000 < 40 + 200 * u ? (sd / 0x3fffffff - 1) : 0) * 0.5 * u;
      z[i] = Math.round(Math.tanh(2.5 * v * buzz) * q) / q + arc;
    }
    const at = T(24) - 0.03 - len / SR;
    putf(heyBuf, z, at, 0.75, Math.round(0.02 * SR), len, Math.round(0.004 * SR));
  }
  // NOTRE-DAME (@jeffrey 2026-12-04: "around 1:05 some old style notre dame church bells …
  // source and pitch and sample those and chop and screw"): the real bells of Notre-Dame de
  // Paris (samples/bells, CC0, Mxsmanic on Freesound). At bar 29 Emmanuel, the great bell,
  // strikes — slowed so its ring (≈170 Hz) sits on C, the screw — and its strike is chopped
  // into eighths through bar 30, each slower and lower; under it the whole peal, slowed the
  // same, swells in and out; the end of bar 31 is the great bell backwards, into the break
  if (REVEAL) {
    const big = readF32(resolve(HERE, "../samples/bells/notre-dame-139110.wav")), all = readF32(resolve(HERE, "../samples/bells/notre-dame-139109.wav"));
    // (@jeffrey 2026-12-04: "the church bells are a bit loud … could be pitched higher … or
    // mixed around with the vocals on those parts more"): the ring an octave up, on C4 out of
    // the bottom of his range, ~4 dB down (NDG), and the bus ducks under his voice (voxDuck)
    const rate = 261.63 / 170.5 * (POP ? 2 ** (10 / 1200) : 1), NDG = POP && !process.argv.includes("--quiet-bells") ? 0.85 : 0.6;   /* (@jeffrey 2026-12-06: "the hammering when it turns to church bells, can we highlight that more": +3 dB, and bar 31 hammers on, below) */   // POP: the study read the ring 10 cents under C
    const vary = (y, from, secs, r) => { const n = Math.round(secs * SR), o = Math.round(from * SR), z = new Float32Array(n); for (let j = 0; j < n; j++) { const x = o + j * r, i0 = Math.floor(x); z[j] = (y[i0] ?? 0) + ((y[i0 + 1] ?? 0) - (y[i0] ?? 0)) * (x - i0); } return z; };
    const strike = 14.74;
    const ring = vary(big, strike, 2 * BAR, rate);
    putf(ndL, ring, T(29), 0.9 * NDG, 0, ring.length, Math.round(0.8 * SR));
    putf(ndR, ring, T(29) + 0.011, 0.9 * NDG, 0, ring.length, Math.round(0.8 * SR));
    for (let k = 0; k < 8; k++) {
      const chop = vary(big, strike, BEAT / 2 * 0.9, rate * 0.97 ** k);
      putf(k % 2 ? ndR : ndL, chop, T(30) + k * BEAT / 2, (0.75 - 0.04 * k) * NDG, 0, chop.length, Math.round(0.02 * SR));
    }
    // …and the bell keeps hammering: through the first three beats of bar 31 the strike in
    // sixteenths, climbing back up from where the eighths sank to and growing, side to side,
    // into the great bell backwards
    if (POP && !process.argv.includes("--quiet-bells")) for (let k = 0; k < 12; k++) {
      const chop = vary(big, strike, BEAT / 4 * 0.9, rate * 0.97 ** (7 - 7 * k / 11));
      putf(k % 2 ? ndL : ndR, chop, T(31) + k * BEAT / 4, (0.4 + 0.035 * k) * NDG, 0, chop.length, Math.round(0.015 * SR));
    }
    const peal = vary(all, 3.2, 3 * BAR, rate);
    for (let i = 0; i < peal.length; i++) peal[i] *= Math.sin(Math.PI * i / peal.length) ** 1.5;
    putf(ndL, peal, T(29), 0.5 * NDG, 0, peal.length, 0);
    putf(ndR, peal.map((v, i) => peal[Math.max(0, i - 400)]), T(29), 0.5 * NDG, 0, peal.length, 0);
    const back = vary(big, strike, 1.6, rate).reverse();
    for (let i = 0; i < back.length; i++) back[i] *= (i / back.length) ** 2;
    putf(ndL, back, T(32) - back.length / SR, 0.7 * NDG, 0, back.length, 0);
    putf(ndR, back, T(32) - back.length / SR + 0.007, 0.7 * NDG, 0, back.length, 0);
  }
  // THE EGG SHAKER (@jeffrey 2026-12-04: "a shaker on the end … a dynamic hand shaker / egg
  // shaker … would be nice now to have some rattlin in the track"): the bedroom, bar 92 to
  // the end, played by hand. Each stroke a cloud of beads — short noise grains through a
  // 4-9 kHz band — the push softer in its attack, the pull sharper; sixteenths accented as a
  // hand does (medium on the beat, ghost "e", strong "and", ghost "a"), a little swung and
  // loose, swelling to bar 95 and fading out; the last beat of each two bars a rattle roll
  if (REVEAL) {
    let es = 101;
    const er = () => (es = (es * 1103515245 + 12345) & 0x7fffffff) / 0x7fffffff;
    const stroke = (v, push, len) => {
      const n = Math.round(len * SR), y = new Float32Array(n);
      const beads = Math.round(18 + 30 * v);
      for (let b = 0; b < beads; b++) {   // each bead: a tiny decaying click
        const t0 = Math.floor(n * (push ? Math.pow(er(), 0.7) : Math.pow(er(), 1.8)) * 0.8), bl = 30 + Math.floor(er() * 60), a = (0.3 + 0.7 * er()) * (1 - t0 / n);
        for (let j = 0; j < bl && t0 + j < n; j++) y[t0 + j] += a * (er() * 2 - 1) * Math.exp(-j / 12);
      }
      // band it: high-pass ~4 kHz, soft low-pass ~9 kHz
      let h1 = 0, hx = 0, l1 = 0; const kh = Math.exp(-2 * Math.PI * 4000 / SR), kl = 1 - Math.exp(-2 * Math.PI * 9000 / SR);
      for (let i = 0; i < n; i++) { const hp = kh * (h1 + y[i] - hx); hx = y[i]; h1 = hp; l1 += kl * (hp - l1); y[i] = l1 * v * 0.5; }
      return y;
    };
    const ACC = [0.55, 0.22, 1.0, 0.3];
    for (let bar = BEDROOM_FROM; bar < 98; bar++) {
      const arcV = bar < 95 ? 0.45 + 0.55 * (bar - BEDROOM_FROM) / 3 : Math.max(0.2, 1 - 0.27 * (bar - 95));
      const roll = bar % 2 === 1;
      for (let k = 0; k < 16; k++) {
        const beat = k / 4;
        if (roll && k >= 12) continue;   // the rattle takes the last beat
        const swing = k % 2 ? 0.018 : 0, loose = (er() - 0.5) * 0.012;
        const v = arcV * ACC[k % 4] * (0.85 + 0.3 * er());
        const y = stroke(v, k % 2 === 0, k % 4 === 2 ? 0.11 : 0.07);
        putf(eggBuf, y, T(bar) + beat * BEAT + swing + loose, 1, 0, y.length, 0);
      }
      if (roll) {   // a continuous rattle: thirty-seconds blurring into one shake, swelling into the next bar
        for (let k = 0; k < 8; k++) {
          const v = arcV * (0.35 + 0.65 * k / 7) * (0.8 + 0.3 * er());
          const y = stroke(v, k % 2 === 0, 0.06);
          putf(eggBuf, y, T(bar) + 3 * BEAT + k * BEAT / 8 + (er() - 0.5) * 0.006, 1, 0, y.length, 0);
        }
      }
    }
    console.log("egg shaker: the bedroom, bars 92-97, by hand");
  }
  // THE PROJECTOR WAKES (@jeffrey 2026-12-04: "we still need some machine sounds … or ums or
  // uhs … to show that jeffrey is there / not just piano but some synths … like a bit of the
  // robot … before jeffrey starts / prutti says now"): after Prutti's "look what papa found"
  // and her "does it still work?" (the call, over bars 100-103), the machine clacks on as the
  // march starts, its fan idles, it chirps data, and Jeffrey — the robot inside — mutters
  // "hmmm… uhhh… um, okay…", a little crushed and ring-modulated; then it runs its boot
  // (the drive, a servo, two beeps) into "NOW!"
  if (REVEAL) machineAt = async (on) => {   // called after the call lines, at the end of the talk
    const { shoutPath } = await import("./screams.mjs");   // after Prutti's "let's boot it up!"
    // (@jeffrey 2026-12-05: "the crackling before the initial turn on beeps for the machine … i
    // dont like … its too startling"): the three relay clacks are gone and the power whine is
    // softer; the machine now starts on its two beeps. --relays brings them back
    if (!POP || process.argv.includes("--relays")) for (const [o, f] of [[0, 1200], [0.08, 1650], [0.31, 2400]]) { const r = MACH.relay(f); putf(machBuf, r, on + o, 1, 0, r.length, 0); }
    const pw = MACH.whine(1.4, 50, 900, (u) => Math.min(1, u * 3) * (1 - u) ** 0.7);
    putf(machBuf, pw, on + 0.1, POP ? 0.25 : 0.45, 0, pw.length, Math.round(0.2 * SR));
    const idle = MACH.fan(T(8) - on - 0.2, 10, 95, (u) => Math.min(1, u * 6) * 0.5 * (u > 0.92 ? (1 - u) / 0.08 : 1));
    putf(machBuf, idle, on + 0.2, 0.5, Math.round(0.4 * SR), idle.length, Math.round(0.15 * SR));
    // data chirps: a few square blips on the pentatonic, in thirty-seconds, on beat 4 of each bar
    let cs = 13;
    const cr = () => (cs = (cs * 1103515245 + 12345) & 0x7fffffff) / 0x7fffffff;
    const PENT = [72, 74, 76, 79, 81, 84, 86, 88];
    for (let bar = Math.ceil(on / BAR); bar < 7; bar++) {
      const n = 3 + Math.floor(cr() * 4), t0 = T(bar) + 3 * BEAT + (cr() < 0.4 ? BEAT / 2 : 0);
      for (let k = 0; k < n; k++) {
        const b = MACH.beep(440 * 2 ** ((PENT[Math.floor(cr() * PENT.length)] - 69) / 12), BEAT / 8 * 0.8);
        putf(machBuf, b, t0 + k * BEAT / 8, 0.55 + 0.3 * cr(), 0, b.length, 0);
      }
    }
    // the robot mutters: levelled like his sentence, crushed to 10 bits, ring-modulated at 70 Hz
    const robot = (y) => { let e = 0; for (const v of y) e += v * v; const lv = 0.1 / Math.max(1e-6, Math.sqrt(e / y.length)), f = Math.round(0.02 * SR), q = 2 ** 9;
      return y.map((v, i) => { const x = v * lv * Math.min(1, i / f, (y.length - i) / f); const rm = x * (0.75 + 0.25 * Math.sin(2 * Math.PI * 70 * i / SR)); return Math.round(rm * q) / q; }); };
    // THE AC OS BOOT (@jeffrey 2026-12-04: "when they boot it it should boot 'aesthetic dot
    // computer' … audio stamp … and play the ac os boot sound"): the real one, from
    // fedac/native — audio_boot_beep's two-tone "doo-dah" (E5, B5 80 ms later), then the
    // startup chime C5 E5 G5 C6 at frames 10/20/30/42 of the boot animation (60 fps), every
    // note audio_synth's sine (3 ms attack, its hold, its decay); then the AC audio stamp
    // (pop/marimba/assets/ac-stamp.mp3, jeffrey-pvc "aesthetic dot computer")
    const acSine = (f, hold, vol, atk, dec) => { const n = Math.round((hold + dec) * SR), y = new Float32Array(n);
      for (let i = 0; i < n; i++) { const t = i / SR, e = t < atk ? t / atk : t < hold ? 1 : Math.max(0, 1 - (t - hold) / dec); y[i] = Math.sin(2 * Math.PI * f * t) * e * vol * 0.22; } return y; };
    const chime = [[on + 0.3, 660.0, 0.12, 0.8, 0.002, 0.08], [on + 0.38, 990.0, 0.15, 0.9, 0.002, 0.10],
      ...[[10, 523.3, 0.15, 0.6, 0.10], [20, 659.3, 0.15, 0.6, 0.10], [30, 784.0, 0.15, 0.6, 0.10], [42, 1047.0, 0.20, 0.5, 0.15]]
        .map(([fr, f, h, v, d]) => [on + 0.75 + (fr - 10) / 60, f, h, v, 0.003, d])];
    for (const [t, f, h, v, a, d] of chime) { const y = acSine(f, h, v, a, d); putf(machBuf, y, t, 1, 0, y.length, 0); }
    let s0Boot = on + 1.4;
    // the stamp sings the boot (@jeffrey 2026-12-04: "the stamp voice is off … bad timing …
    // should feel more like robot and more pitched"): its syllables snapped by syllablevox up
    // the chime's own C E G C, then the robot (10-bit, 70 Hz ring), on the downbeat after the chime
    // (@jeffrey 2026-12-04: "no need for the aesthetic dot computer part"): off; --boot-stamp brings it back
    if (process.argv.includes("--boot-stamp")) { const raw = `${WORK}/ac-stamp.wav`, sung = `${WORK}/ac-stamp-sung.wav`;
      if (!existsSync(raw)) sh("ffmpeg", ["-y", "-v", "error", "-i", resolve(HERE, "../../marimba/assets/ac-stamp.mp3"), "-af", "silenceremove=start_periods=1:start_threshold=-45dB,areverse,silenceremove=start_periods=1:start_threshold=-45dB,areverse", "-ac", "1", "-ar", String(SR), "-c:a", "pcm_f32le", raw]);
      if (!existsSync(sung) && sh(PY, [resolve(HERE, "syllablevox.py"), raw, sung, "--seed", "53", "--root", "72", "--grid", "0.5", "--shift", "0", "--swing", "0", "--jumps", "0,4,7,12,12,7,4,0"]).status !== 0) throw new Error("syllablevox could not sing the stamp");
      const y = robot(readF32(sung)), at = Math.ceil((on + 1.5) / BAR - 1e-6) * BAR;
      putf(heyBuf, y, at, 1.6, 0, y.length, Math.round(0.08 * SR));
      s0Boot = at + y.length / SR + BEAT / 2;
      console.log(`intro: AC OS boot at ${on.toFixed(2)} s, the stamp sung at ${at.toFixed(2)} s for ${(y.length / SR).toFixed(2)} s`); }
    // (@jeffrey 2026-12-04: "i dont like the hmmm uhhh"): the mutters are off; --mutters brings them back
    if (process.argv.includes("--mutters")) for (const [id, at, g] of (() => { const s0 = s0Boot, s1 = T(6) + BEAT, step = (s1 - s0) / 3;   // the mutters spread over what is left before the boot
      return [["hmm", s0, 1.5], ["uh", s0 + step, 1.5], ["um", s0 + 2 * step, 1.7]].filter(([, t]) => t < T(6) + BEAT); })()) {
      const y = robot(readF32(shoutPath(id)));
      putf(heyBuf, y, at, g, 0, y.length, Math.round(0.05 * SR));
    }
    // the boot into "NOW!" (Prutti's line ends a beat-ish before bar 8)
    const dv = MACH.drive(0.8, 24); putf(machBuf, dv, T(6) + 2 * BEAT, 0.9, 0, dv.length, 0);
    const sv = MACH.servo(0.35, 180, 460); putf(machBuf, sv, T(6) + 3 * BEAT + 0.1, 0.9, 0, sv.length, 0);
    const b1 = MACH.beep(1568, 0.07), b2 = MACH.beep(2093, 0.11);
    putf(machBuf, b1, T(7) - 0.42, 1, 0, b1.length, 0); putf(machBuf, b2, T(7) - 0.31, 1, 0, b2.length, 0);
    // THE LAST BEEP ECHOES (@jeffrey 2026-12-06: "can the last beep before the first drop have
    // some reverb / computer beeep beeep beeeop echo … like some doppler"): its echoes go out in
    // dotted eighths, left, right, each lower (moving away: a doppler fall more each time, and
    // gliding down as it sounds), longer, darker and quieter, the last bending down nine
    // semitones ("beeeop"); all in a hall that is gone by the drop. --no-beep-echo: dry
    if (POP && !process.argv.includes("--no-beep-echo")) {
      const t0 = T(7) - 0.31, d = 3 * BEAT / 4, end = T(8) - 0.12, sum = new Float32Array(Math.round((end - t0 + 0.6) * SR));
      const glideBeep = (f0, f1, sec, dark) => { const n = Math.round(sec * SR), y = new Float32Array(n), a = 1 - Math.exp(-2 * Math.PI * dark / SR); let ph = 0, lp = 0;
        for (let i = 0; i < n; i++) { const f = f0 * (f1 / f0) ** ((i / n) ** 1.5); ph += f / SR; lp += a * (Math.tanh(3 * Math.sin(2 * Math.PI * ph)) - lp); y[i] = lp * Math.min(1, i / 48, (n - i) / 240) * 0.07; }
        return y; };
      for (let i = 0; i < b2.length; i++) sum[i] += b2[i];
      let k = 1;
      for (; t0 + k * d < end; k++) {
        const last = t0 + (k + 1) * d >= end, f0 = 2093 * 2 ** (-1.2 * k / 12), f1 = f0 * 2 ** ((last ? -9 : -1.5) / 12);
        const y = glideBeep(f0, f1, 0.11 + 0.05 * k + (last ? 0.15 : 0), 7000 / k), g = 0.75 ** (k - 1), o = Math.round(k * d * SR);   // (the first as loud as the beep: at 0.8·0.62^k they sat 6-24 dB under it, unheard in the march)
        putf(k % 2 ? glitchL : glitchR, y, t0 + k * d, g, 0, y.length, Math.round(0.03 * SR));
        for (let i = 0; i < y.length && o + i < sum.length; i++) sum[o + i] += g * y[i];
      }
      const gone = Math.round((T(8) + 0.05 - t0) * SR), fall = Math.round(0.25 * SR);
      for (const [hb, spread] of [[cathL, 0], [cathR, 23]]) {
        const w = hall(sum, { room: 0.9, damp: 0.35, tail: 1.6, spread });
        for (let i = gone - fall; i < w.length; i++) w[i] *= i < gone ? (gone - i) / fall : 0;   // gone by the drop
        putf(hb, w, t0, 0.55, 0, Math.min(w.length, gone), 0);
      }
      console.log(`beep: the last boot beep echoes ${k - 1} times, falling away, into a hall gone by the drop`);
    }
  };
  // THE OSCILLATOR (@jeffrey 2026-12-04: "at 0:17 can we start up a sine wave oscillator,
  // so people kind of are like OHHH it's techno"): at bar 5 a sine powers up — from 28 Hz,
  // gliding up to the chord's root over a bar as it fades in — then locks into sixteenths,
  // each pulse a little shorter and a little more driven as the march runs out, the octave
  // jumping on the off-beats in the last bar, cut dead on the drop
  if (REVEAL) {
    const t0 = T(5), t1 = T(8), n = Math.round((t1 - t0) * SR), y = new Float32Array(n), S16 = BEAT / 4;
    const ROOT = { Am: 45, F: 41, G: 43, C: 48 };
    let ph = 0;
    for (let i = 0; i < n; i++) {
      const t = i / SR, x = t / (t1 - t0), bar = 5 + Math.floor(t / BAR), k = Math.floor(t / S16), u = (t % S16) / S16;
      const root = ROOT[chord(bar)] ?? 45, up = bar === 7 && k % 2 ? 12 : 0;
      const target = 440 * 2 ** ((root + up - 69) / 12);
      const f = t < BAR ? 28 * (target / 28) ** Math.min(1, t / BAR) ** 2 : target;
      ph += f / SR;
      // (the held tone hands over to the first pulse without a gap: cut to zero on the bar line
      // and risen again in 2 ms it was a click, @jeffrey 2026-12-06 "little clicks i dont like")
      const gate = t < BAR ? 1 : Math.max(Math.exp(-u / (0.55 - 0.3 * x)) * Math.min(1, u / 0.02), t < BAR + S16 ? Math.exp(-((t - BAR) / S16) / 0.08) : 0);
      const drive = 1 + 3 * x;
      y[i] = Math.tanh(drive * Math.sin(2 * Math.PI * ph)) / Math.tanh(drive) * gate * Math.min(1, t / (0.8 * BAR)) * (0.5 + 0.5 * x);
    }
    putf(oscBuf, y, t0, 0.55, 0, n, Math.round(0.004 * SR));
    // …and an octave above it, starting up a bar sooner (@jeffrey: "when the sine waves start
    // up can we start up a higher octave one, a bit sooner"): the same power-up glide, then
    // pulsing on the off-sixteenths against the low one
    {
      const u0 = T(4), m = Math.round((t1 - u0) * SR), z = new Float32Array(m);
      let ph2 = 0;
      for (let i = 0; i < m; i++) {
        const t = i / SR, x = t / (t1 - u0), bar = 4 + Math.floor(t / BAR), k = Math.floor(t / S16), u = (t % S16) / S16;
        const target = 440 * 2 ** (((ROOT[chord(bar)] ?? 45) + 12 - 69) / 12);
        const f = t < BAR ? 56 * (target / 56) ** Math.min(1, t / BAR) ** 2 : target;
        ph2 += f / SR;
        const gate = t < BAR ? 1 : Math.max((k % 2 ? 1 : 0.35) * Math.exp(-u / 0.4) * Math.min(1, u / 0.02), t < BAR + S16 ? Math.exp(-((t - BAR) / S16) / 0.08) : 0);
        z[i] = Math.sin(2 * Math.PI * ph2) * gate * Math.min(1, t / (0.8 * BAR)) * (0.35 + 0.45 * x);
      }
      putf(oscBuf, z, u0, 0.4, 0, m, Math.round(0.004 * SR));
    }
  }
  // BUBBLES (@jeffrey 2026-12-04: "the 1:12-1:16 butter part can we have bubbles / bubble
  // synth pop sounds" — then "longer decay, more envelopey, on the buuutter, and encompass
  // 'em"): under the butterflyyy round, bubbles all around the head — each a sine that
  // swells in over 15-60 ms, shoots up in pitch as it pops (a bubble's note climbs as it
  // shrinks) and then rings on, settling, for a quarter to most of a second, with a little
  // wobble; on the sixteenths, a few at first and then a froth, each on a note of the
  // chord, placed anywhere from hard left to hard right, the lot through a hall
  if (REVEAL) {
    const PCB2 = { C: [0, 4, 7], F: [5, 9, 0], G: [7, 11, 2], Am: [9, 0, 4], Dm: [2, 5, 9] };
    let seed = 41; const r = () => { seed = (seed * 1103515245 + 12345) & 0x7fffffff; return seed / 0x7fffffff; };
    const span = Math.round(4.6 * BAR * SR), BL = new Float32Array(span), BR = new Float32Array(span);
    for (let bar = 72; bar < 76; bar++) for (let s = 0; s < 16; s++) {
      const x = (bar - 72 + s / 16) / 4, count = r() < 0.35 + 0.6 * x ? 1 + Math.floor(r() * (1 + 3 * x)) : 0;
      for (let c = 0; c < count; c++) {
        const pcs = PCB2[chord(bar)], m = (POP ? 48 : 55)   /* POP: the table is pitch classes from C; on 55 every chord sounded a fifth up (D F# A over the G pedal) */ + 12 * Math.floor(r() * 2)   /* an octave lower ("all lower pitched") */ + pcs[Math.floor(r() * 3)];
        const f0 = 440 * 2 ** ((m - 69) / 12), att = 0.015 + 0.045 * r(), tau = 0.12 + 0.3 * r(), dur = att + 4 * tau;
        const n = Math.round(dur * SR), y = new Float32Array(n), wob = 4 + 5 * r();
        let ph = 0;
        for (let j = 0; j < n; j++) {
          const t = j / SR, rise = 1 - Math.exp(-t / 0.035);
          ph += f0 * (1 + (POP ? 1 : 0.9) * rise) * (1 + 0.006 * Math.sin(2 * Math.PI * wob * t)) / SR;
          const env = t < att ? Math.sin((Math.PI / 2) * t / att) ** 2 : Math.exp(-(t - att) / tau);
          y[j] = Math.sin(2 * Math.PI * ph) * env;
        }
        const t = (s / 16 + bar - 72) * BAR + (c ? r() * BEAT / 8 : 0) + (r() - 0.5) * 0.006, o = Math.round(t * SR);
        const pan = r() * 2 - 1, gl = Math.cos((pan + 1) * Math.PI / 4), gr = Math.sin((pan + 1) * Math.PI / 4), g = 0.14 + 0.2 * x;
        for (let j = 0; j < n && o + j < span; j++) { BL[o + j] += g * gl * y[j]; BR[o + j] += g * gr * y[j]; }
      }
    }
    const wl = hall(BL, { room: 0.88, damp: 0.3, tail: 2.5 }), wr = hall(BR, { room: 0.88, damp: 0.3, tail: 2.5, spread: 23 });
    const r0 = (y) => { let a = 0, c = 0; for (let i = 0; i < y.length; i += 9) { a += y[i] * y[i]; c++; } return Math.sqrt(a / Math.max(1, c)); };
    const wk = 0.5 * r0(BL) / Math.max(1e-9, r0(wl));
    const OL = new Float32Array(wl.length), OR = new Float32Array(wr.length);
    for (let i = 0; i < OL.length; i++) { OL[i] = (BL[i] ?? 0) + wk * wl[i]; OR[i] = (BR[i] ?? 0) + wk * wr[i]; }
    putf(bubL, OL, T(72), 1, 0, OL.length, Math.round(1.5 * SR));
    putf(bubR, OR, T(72), 1, 0, OR.length, Math.round(1.5 * SR));
  }
  // THE DROP KICK (@jeffrey 2026-12-04: "i think we should add a kick in there"): four on
  // the floor for the four drop bars at each door, under the cube's own pattern (a beat
  // the cube already kicks isn't doubled)
  for (const door of [8, 76]) for (let bar = door; bar < door + 4; bar++) {
    const own = new Set(rubikBar(bar, { backbeat: arc(bar) >= 0.3 }).filter((h) => h.voice === "kick").map((h) => h.beat));
    for (let b = 0; b < 4; b++) {
      if (own.has(b)) continue;
      const t = T(bar) + b * BEAT, g = bar === door && b === 0 ? 1.15 : 1;
      put(kickBuf, thump, t, 0.9 * g);
      if (BANG) put(kickBuf, BANG, t, 0.8 * g);
      if (!JS) SCORE.push(`duck ${t.toFixed(4)} ${duckDepth(t).toFixed(3)} ${DUCK_TAU}`);
    }
  }
  console.log(`rubik: ${hits} hits over bars 8–95 · e.g. ${describeBar(17)}`);
}

// ── --bach: THE HORN. A muted trumpet off to the side answers his lines,
// low and lazy, behind the beat — Chet Baker, not a section (Freesound
// 374117 by sgossner, CC0, one staccato A3, pitched to each note) ───────
const hornBuf = BUS("horn");
if (BACH) {
  const TRP = `${HERE}/../../wattajetta/assets/trumpet/374117-trumpet-staccato-A3.wav`;
  if (existsSync(TRP)) {
    const trp = readF32(TRP), notes = {};
    const note = (m) => (notes[m] ??= repitch(trp, 2 ** ((m - 57) / 12)));
    // answers: [beat, frac, midi] figures, in the gap after each line (C major, A3 to E4)
    const FIGS = [
      [[2, 0, 64], [2, SWING, 62], [3, 0, 60]],
      [[2, SWING, 55], [3, 0, 57], [3, SWING, 60], [4, 0, 62]],
      [[2, 0, 64], [3, 0, 64], [3, SWING, 62], [4, 0, 60], [4, SWING, 57]],
      [[2, 2 / 3, 60], [3, 0, 62], [3, 2 / 3, 64], [4, 0, 62]],
    ];
    let k = 0;
    for (const door of [8, 24, 40, 56, 76]) for (const line of [3, 7, 11, 15]) {
      const bar = door + line;
      if (bar >= 96) continue;
      if (POCKET && !(door === 56 && line === 7 || door === 76 && line === 7)) continue;
      FIGS[k++ % FIGS.length].forEach(([beat, frac, m], i) =>
        put(hornBuf, note(m), T(bar) + (beat - 1 + frac) * BEAT + 0.02 + (i % 2 ? 0.008 : 0), 0.5 * (i === 0 ? 1 : 0.85)));
    }
  }
}

// ── WASH: the chart's sustained-brightness bed. Band-passed noise
// sixteenths with a long exhale — the layer our mixes never had ───────
const washBuf = BUS("wash"), washBuf2 = BUS("wash2");
if (!POCKET) {
  // white noise → crude 5–12k bandpass (one-pole HP at 5k on noise,
  // then difference against a 12k LP); two independent hits so the two
  // sides of the stage decorrelate honestly
  const mkHit = () => {
    const hitN = Math.floor(0.14 * SR);
    const hit = new Float32Array(hitN);
    let lp1 = 0, lp2 = 0;
    const a1 = 1 - Math.exp(-2 * Math.PI * 5000 / SR);
    const a2 = 1 - Math.exp(-2 * Math.PI * 12000 / SR);
    for (let j = 0; j < hitN; j++) {
      const w = rnd() * 2;
      lp1 += a1 * (w - lp1); lp2 += a2 * (w - lp2);
      const band = lp2 - lp1;
      const t = j / SR;
      hit[j] = band * Math.min(t / 0.004, 1) * Math.exp(-t / 0.09);
    }
    return hit;
  };
  const hitL = mkHit(), hitR = mkHit();
  for (let s = 0; s < 96 * 16; s++) {
    const t = s * BEAT / 4 + (BACH && s % 2 ? (SWING - 0.5) * BEAT / 2 : 0), bar = Math.floor(t / BAR);
    if (QUIET("wash", bar)) continue;
    const on16 = s % 4;                                  // 0=beat 2=offbeat
    const g = (on16 === 2 ? 1.0 : on16 === 0 ? 0.6 : 0.4)
      * (SEC(bar) === "finale" ? 1.25 : inBreak(bar) ? 0.7 : 1);
    put(washBuf, hitL, t + eager(), g * gateAt(t));
    put(washBuf2, hitR, t + eager(), g * 0.85 * gateAt(t));
  }
}

// ── TEXTURES: the bicycle childhood — spokes tick through the verses,
// cards riffle at the doors, a fan whirs the break and the outro,
// cloth moves close in the verses, synthesized air swells the doors ──
const texSpokes = BUS("spokes"), texCards = BUS("cards");
const texFan = BUS("fan"), texMat = BUS("mat");
const texAir = BUS("air");
if (!POCKET) {
  const sp = existsSync(`${REAL}/spokes.wav`) ? readF32(`${REAL}/spokes.wav`) : null;
  if (sp) for (let st = 0; st < 96 * 16; st++) {
    const t = st * BEAT / 4, bar = Math.floor(t / BAR);
    const sec = SEC(bar);
    if (!sec.startsWith("verse") && sec !== "break") continue;
    if (st % 4 === 1 || st % 4 === 3)
      put(texSpokes, sp, t + eager(), 0.5 + 0.3 * Math.abs(rnd()));
  }
  const cards = existsSync(`${REAL}/cards.wav`) ? readF32(`${REAL}/cards.wav`) : null;
  if (cards) for (const door of [8, 24, 40, 56, 72, 76, 96])
    put(texCards, cards, T(door) - (cards.length / SR) * 0.9, 0.9);
  const fan = existsSync(`${REAL}/fan.wav`) ? readF32(`${REAL}/fan.wav`) : null;
  if (fan) for (const [b0, b1, g] of [[72, 96, 0.45], [96, 100, 0.32]]) {
    const span = (b1 - b0) * BAR, step = fan.length / SR - 1.0;
    for (let off = 0; off < span; off += step)
      putf(texFan, fan, T(b0) + off, g, Math.floor(1.0 * SR), fan.length, Math.floor(1.0 * SR));
  }
  const mat = existsSync(`${REAL}/material.wav`) ? readF32(`${REAL}/material.wav`) : null;
  if (mat) for (let bar = 8; bar < 96; bar += 8) {
    if (!SEC(bar).startsWith("verse")) continue;
    put(texMat, mat, T(bar) + BEAT * (1 + Math.abs(rnd()) * 2), 0.38);
  }
  { // AIR — soft band-passed noise swells, synthesized
    const swellN = Math.floor(1.6 * SR);
    const swell = new Float32Array(swellN);
    let lp = 0; const aa = 1 - Math.exp(-2 * Math.PI * 1800 / SR);
    for (let j = 0; j < swellN; j++) {
      lp += aa * (rnd() * 2 - lp);
      const x = j / swellN;
      swell[j] = lp * Math.sin(Math.PI * x) ** 2;
    }
    for (const door of [24, 56, 76]) put(texAir, swell, T(door) - 1.5, 1.1);
    for (let bar = 0; bar < 96; bar++) {
      if (!SEC(bar).startsWith("chorus")) continue;
      put(texAir, swell, T(bar) + Math.abs(rnd()) * 2, 0.16);
    }
  }
}
// wobbles, wannadash-style: the fan breathes through a slow filter,
// the spokes shimmer in amplitude
wob(texFan, { sampleRate: SR, target: "filter", rate: 0.13,
  depth: 0.7, baseCutoffHz: 2600 });
wob(texSpokes, { sampleRate: SR, target: "amp", rate: 4.07, depth: 0.25 });

const PIANO = resolve(REPO, "fedac/native/samples/piano"), anchors = new Map(), notes = new Map();
const anchorOf = (m) => Math.min(96, Math.max(21, 21 + 3 * Math.round((m - 21) / 3)));
const anchor = (a) => {
  if (!anchors.has(a)) {
    const b = readFileSync(resolve(PIANO, `${a}.raw`));
    const x = new Float32Array(b.buffer.slice(b.byteOffset, b.byteOffset + (b.length & ~3)));
    let pk = 1e-9; for (const v of x) pk = Math.max(pk, Math.abs(v));
    anchors.set(a, { x, pk });
  }
  return anchors.get(a);
};
// one note: the anchor repitched, held for `beats`, then damped over 0.22 s (cached by pitch and length)
const pianoNote = (m, beats) => {
  const key = `${m}:${beats}`;
  if (!notes.has(key)) {
    const a = anchorOf(m), { x, pk } = anchor(a), rate = 2 ** ((m - a) / 12), held = Math.round(beats * BEAT * SR);
    const n = Math.min(Math.floor((x.length - 2) / rate), held + Math.round(0.9 * SR)), y = new Float32Array(Math.max(0, n));
    for (let i = 0; i < n; i++) {
      const p = i * rate, j = Math.floor(p), f = p - j, damp = i < held ? 1 : Math.exp(-(i - held) / (0.22 * SR));
      y[i] = (x[j] * (1 - f) + x[j + 1] * f) / pk * damp * Math.min(1, (n - i) / (0.03 * SR));
    }
    notes.set(key, y);
  }
  return notes.get(key);
};

// --reveal: THE UPRIGHT (@jeffrey 2026-12-04: "an actual upright sampled piano … so it
// sounds more human, has hammers"). Meta Piano (facebookincubator/Meta-open-sound, CC0):
// a real upright, every key A0–C8, four velocity layers ~20 dB apart, 48 k. Every note
// plays its own key (no repitching), and the velocity CHOOSES the layer, so a soft
// strike is a soft hammer, not a loud one turned down. Lives in the cache; fetch with
// pop/imab/bin/fetch-upright.sh
const UPRIGHT = resolve(process.env.HOME, ".cache/ac/samples/meta-piano");
const UP_NAMES = ["C", "Cs", "D", "Ds", "E", "F", "Fs", "G", "Gs", "A", "As", "B"];
const upNotes = new Map();
let upScale = 0;
const uprightNote = (m, beats, vel) => {
  const layer = vel < 0.42 ? 1 : vel < 0.62 ? 2 : vel < 0.85 ? 3 : 4;
  const key = `${m}:${beats}:${layer}`;
  if (!upNotes.has(key)) {
    const mm = Math.max(21, Math.min(108, m));
    const file = (l, n) => `${UPRIGHT}/INSPiano_Vel0${l}_${UP_NAMES[n % 12]}${Math.floor(n / 12) - 1}_01.wav`;
    if (!existsSync(file(layer, mm))) throw new Error(`upright sample missing: ${file(layer, mm)} — run pop/imab/bin/fetch-upright.sh`);
    if (!upScale) { let pk = 1e-9; for (const v of readF32(file(4, 60))) pk = Math.max(pk, Math.abs(v)); upScale = 1 / pk; }
    const x = readF32(file(layer, mm)), held = Math.round(beats * BEAT * SR);
    const n = Math.min(x.length, held + Math.round(0.6 * SR)), y = new Float32Array(n);
    for (let i = 0; i < n; i++) y[i] = x[i] * upScale * (i < held ? 1 : Math.exp(-(i - held) / (0.16 * SR)));   // the damper
    upNotes.set(key, y);
  }
  return upNotes.get(key);
};

// A pitched piano hammer supplies both the attack and a tiny octave glint.
// Shorten the damper envelope, then feed the last note of a phrase to a tempo delay.
const glassNotes = new Map();
const glass = (midi) => {
  if (!glassNotes.has(midi)) {
    const body = pianoNote(midi, 1.5), overtone = pianoNote(midi + 12, 0.25);
    const n = Math.min(body.length, Math.round(0.9 * SR));
    const y = Float32Array.from(body.subarray(0, n), (v, i) =>
      Math.tanh(1.7 * (v + 0.16 * (overtone[i] ?? 0))) * Math.exp(-i / (0.22 * SR)));
    glassNotes.set(midi, y);
  }
  return glassNotes.get(midi);
};
if (PRISM) {
  for (const [name, midi] of [["C5", 72], ["G5", 79], ["C6", 84]]) XY[name] = glass(midi);
}
// ── XYLO CHANT: the hook cell echoed through every chorus; the finale
// adds the LIFT answer (new material late — One Step lesson 4) ────────
const xyloBuf = BUS("xylo");
const FIG = [
  [0, 1, "C5"], [0, 1.75, "G5"], [0, 2, "C5"], [0, 3, "C5"], [0, 4, "C5"],
  [1, 1.5, "C5"], [1, 2.5, "C6"], [1, 3.5, "C5"], [1, 4, "C5"], [1, 4.5, "C5"],
];
const LIFT = [ // bar-5 flavor: the flare, up and out
  [0, 1, "C5"], [0, 1.75, "G5"], [0, 2, "C6"], [0, 3.5, "C6"], [0, 4, "G5"],
  [1, 1, "C6"], [1, 2, "G5"], [1, 3, "C5"], [1, 4, "G5"],
];
for (const base of [32, 64]) // back half of each full chorus
  for (let rep = 0; rep < 4; rep += 2)
    for (const [bo, beat, note] of FIG) {
      const t = T(base + rep + bo) + (beat - 1) * BEAT;
      put(xyloBuf, XY[note], t + eager(), 0.45 * (1 + rnd() * 0.15) * gateAt(t));
    }
for (let base = 80; base < 96 && !BACH; base += 4) {  // the finale answer, new (--bach: the stretto below)
  for (const [bo, beat, note] of FIG) {
    const t = T(base + bo) + (beat - 1) * BEAT;
    put(xyloBuf, XY[note], t + eager(), 0.5 * (1 + rnd() * 0.12));
  }
  for (const [bo, beat, note] of LIFT) {
    const t = T(base + 2 + bo) + (beat - 1) * BEAT;
    put(xyloBuf, XY[note], t + eager(), 0.5 * (1 + rnd() * 0.12));
  }
}

if (LEAN) {   // the short cute ending: a sixteenth run up the hook cell, landing on C
  for (const [beat, note, g] of [[3, "C5", 0.4], [3.5, "G5", 0.42], [4, "C6", 0.45], [4.5, "G5", 0.42]])
    put(xyloBuf, XY[note], T(97) + (beat - 1) * BEAT, g);
  for (const [note, g] of [["C5", 0.5], ["G5", 0.4], ["C6", 0.5]]) put(xyloBuf, XY[note], T(98), g);
}

// ── --bach: THE SUBJECT. His hook handed round the way Bach hands a
// subject round: stated on a music box, answered a fifth up, turned upside
// down, and in the finale entering on top of itself. Notes are the notepat
// ground truth (c g c c c · c h c c c · g f e d · e e d · c c c) as scale
// steps from C ─────────────────────────────────────────────────────────
const glockBuf = BUS("glock");
const SUBJ = [ // [bar, beat, step, beats held]
  [0, 1, 0, 0.75], [0, 1.75, 4, 0.25], [0, 2, 0, 1], [0, 3, 0, 1], [0, 4, 0, 1],
  [1, 1.5, 0, 1], [1, 2.5, 7, 1], [1, 3.5, 0, 0.5], [1, 4, 0, 0.5], [1, 4.5, 0, 1],
  [2, 1, 4, 0.75], [2, 1.75, 3, 0.25], [2, 2, 2, 1], [2, 3, 1, 2],
  [3, 1, 2, 0.5], [3, 1.5, 2, 0.5], [3, 2, 1, 1], [3, 3, 0, 0.5], [3, 3.5, 0, 0.5], [3, 4, 0, 1.5],
];
const FORMS = { subject: (st) => st, answer: (st) => st + 4, inverse: (st) => -st, "inverse-answer": (st) => 4 - st };
const subject = (bar0, form, tonic, preset, gain, decayMul = 1) => {
  for (const [bo, beat, st, held] of SUBJ) {
    const step = FORMS[form](st), oct = Math.floor(step / 7);
    const midi = tonic + DIAT[((step % 7) + 7) % 7] + 12 * oct;
    const t = T(bar0 + bo) + (beat - 1) * BEAT;
    if (PRISM) {
      const y = glass(midi);
      const accent = beat === 1 ? 0.83 : 0.61;
      const strike = t + (beat === 1 ? 0 : 0.009);
      put(glockBuf, y, strike, gain * accent);
      if (bo === 3 && beat === 4) put(glockBuf, y, strike + 0.75 * BEAT, gain * 0.23);
    } else mar({ startSec: t, midi, durSec: held * BEAT, gain: gain * gateAt(t), preset, decayMul }, glockBuf);
  }
};
if (BACH) {
  // the way in: a music box states it under his first words, the vibes
  // answer a fifth up two bars later (a canon), then a kalimba restates it
  // while the music box plays it upside down above
  if (!REVEAL) subject(0, "subject", 84, "glockenspiel", 0.5);
  if (!STORY) subject(2, "answer", 72, "vibraphone_off", 0.55, 0.6);
  if (REVEAL) {
    // the band's own sections: the pre-choruses climb (subject, then the answer
    // a fifth up), verse 2 varies it over the walking bass (kalimba, its
    // inversion, the answer, the subject again on top)
    for (const b of [16, 48]) { subject(b, "subject", 84, "glockenspiel", 0.45); subject(b + 4, "answer", 72, "vibraphone_off", 0.5, 0.6); }
    subject(40, "subject", 72, "kalimba", 0.6);
    subject(44, "inverse", 84, "glockenspiel", 0.4);
  }
  if (!REVEAL) subject(4, "subject", 72, "kalimba", 0.7);
  if (!REVEAL) subject(4, "inverse", 84, "glockenspiel", 0.35);
  // chorus 2: the counter-subject — the hook inverted, two beats behind the voice
  for (const b of (STORY && !REVEAL ? [64] : [56, 60, 64, 68])) subject(b + 0.5, "inverse", 72, "vibraphone_off", 0.4, 0.6);
  // the break: alone over the G pedal, the subject inverted around G
  subject(72, "inverse-answer", 72, "glockenspiel", 0.55);
  // the finale is a stretto: each entry starts before the last has finished
  for (const b of (POCKET && !REVEAL ? [84] : [76, 80, 84, 88])) {
    subject(b, "subject", 84, "glockenspiel", 0.4);
    subject(b + 1, "answer", 72, "vibraphone_off", 0.4, 0.6);
    subject(b + 2, "inverse", 72, "kalimba", 0.5);
  }
  // the cadence: over G the fourth (C) is held and falls to the third (B)
  // under the seventh (F), and the record resolves to C at bar 96
  mar({ startSec: T(95), midi: 72, durSec: 2 * BEAT, gain: 0.55, preset: "vibraphone_off" }, glockBuf);
  mar({ startSec: T(95) + 2 * BEAT, midi: 71, durSec: 2 * BEAT, gain: 0.55, preset: "vibraphone_off" }, glockBuf);
  mar({ startSec: T(95), midi: 77, durSec: 4 * BEAT, gain: 0.35, preset: "vibraphone_off" }, glockBuf);
  mar({ startSec: T(96), midi: 76, durSec: 6 * BEAT, gain: 0.45, preset: "vibraphone_off", decayMul: 1.4 }, glockBuf);
  mar({ startSec: T(96), midi: 84, durSec: 6 * BEAT, gain: 0.35, preset: "glockenspiel" }, glockBuf);
}

// ── --reveal: POWER CHORDS (@jeffrey 2026-12-04: "throw on some power chord with the
// voice", and the beat growing from dance into rock by the end). The aesthetina guitar:
// Karplus-Strong strings (root, fifth, octave) summed into one overdriven amp and a cab
// low-pass, double-tracked hard left and right. Chorus 1 rings one chord a bar; the
// butter builds chug in palm-muted eighths getting louder; chorus 2 and the finale play
// the drop riff — ring, two chugs, a pushed ring, an upstroke ─────────────
const gtrL = BUS("gtrL"), gtrR = BUS("gtrR");
if (REVEAL) {
  const POWER_ROOT = { C: 48, F: 41, G: 43, Am: 45, Dm: 50 };   // C3 F2 G2 A2 D3
  // REAL STRINGS (@jeffrey: the synthesized chords were "wayy too disharmonic … should be
  // real sampled … more blended tonally … strings should not be plucked all at once … a bit
  // of trippage"). Meta Steel Guitar (facebookincubator/Meta-open-sound, CC0): every string
  // sampled chromatically, three velocity layers, in ~/.cache/ac/samples/meta-steel-guitar
  // (bin/fetch-guitar.sh). The power chord is fingered as a player would — root on the low E
  // or A string, fifth and octave on the next two — and strummed: each string lands 18-45 ms
  // after the last, never evenly. A soft amp and a cab low-pass blend the three into one tone.
  const GTR = resolve(process.env.HOME, ".cache/ac/samples/meta-steel-guitar");
  const STR = [["LowE", 40], ["A", 45], ["D", 50], ["G", 55], ["B", 59], ["HighE", 64]];
  const NN = ["C", "Cs", "D", "Ds", "E", "F", "Fs", "G", "Gs", "A", "As", "B"];
  const gtrCache = new Map();
  const stringNote = (si, m, layer) => {
    const f = `${GTR}/INSGuitarSteel_String${STR[si][0]}_Vel0${layer}_${NN[m % 12]}${Math.floor(m / 12) - 1}_01.wav`;
    if (!existsSync(f)) throw new Error(`guitar sample missing: ${f} — run pop/imab/bin/fetch-guitar.sh`);
    return readF32(f);
  };
  let gtrPk = 0;
  const strum = (root, dur, { mute = false, up = false, seed = 0 } = {}) => {
    const key = `${root}:${dur.toFixed(3)}:${mute}:${up}:${seed}`;
    if (gtrCache.has(key)) return gtrCache.get(key);
    const si = root < 45 ? 0 : 1;                                   // the root on low E below A2, else on A
    const notes = [[si, root], [si + 1, root + 7], [si + 2, root + 12]];
    const order = up ? [...notes].reverse() : notes;
    const layer = mute ? 2 : 3, ring = mute ? 0.13 : dur;
    const n = Math.ceil((ring + (mute ? 0.08 : 0.9)) * SR), buf = new Float32Array(n);
    let off = 0;
    order.forEach(([s, m], j) => {
      const hh = ((Math.imul(root * 131 + seed * 977 + j * 53 + (up ? 7 : 0), 2654435761) >>> 0) % 1000) / 1000;
      if (j) off += Math.round((0.018 + 0.027 * hh) * SR);   // the trip
      const x = stringNote(s, m, layer);
      for (let k = 0; k + off < n && k < x.length; k++) {
        const t = k / SR, env = t < ring ? 1 : Math.exp(-(t - ring) / (mute ? 0.03 : 0.35));
        buf[k + off] += x[k] * env * (j === 0 ? 1 : 0.85);
      }
    });
    if (!gtrPk) { for (const v of stringNote(1, 45, 3)) gtrPk = Math.max(gtrPk, Math.abs(v)); gtrPk = gtrPk || 1; }
    const lpHz = mute ? 1600 : 3000, a = 1 - Math.exp(-2 * Math.PI * lpHz / SR), y = new Float32Array(n);
    let lp1 = 0, lp2 = 0;
    for (let k = 0; k < n; k++) {
      const d = Math.tanh(1.8 * buf[k] / gtrPk) / Math.tanh(1.8);    // a soft amp: warmth, not fuzz
      lp1 += a * (d - lp1); lp2 += a * (lp1 - lp2); y[k] = lp2;
    }
    gtrCache.set(key, y);
    return y;
  };
  const S16 = BEAT / 4;
  const hit = (bar, s16, len16, g, o = {}) => {
    const r = POWER_ROOT[chord(bar)] ?? 48, len = len16 * S16 * 0.97;
    // two players, left and right: each their own trip and a few ms apart
    put(gtrL, strum(r, len, { mute: o.mute, up: o.up, seed: (bar * 16 + s16) % 7 }), T(bar) + s16 * S16 + 0.003, g);
    put(gtrR, strum(r, len, { mute: o.mute, up: o.up, seed: 7 + (bar * 16 + s16 + 3) % 7 }), T(bar) + s16 * S16 + 0.013, g * 0.96);
  };
  for (let bar = 8; bar < 96; bar++) {
    const sec = SEC(bar);
    if (inBreak(bar) && bar < 72) continue;
    const build = [20, 21, 22, 23, 52, 53, 54, 55, 72, 73, 74, 75].includes(bar);
    if (build) {   // the butter builds: palm-muted eighths, louder each bar and through the bar
      const k = bar % 4;
      for (let e = 0; e < 8; e++) hit(bar, 2 * e, 2, 0.35 + 0.12 * k + 0.02 * e, { mute: true });
    } else if (bar >= 56 && sec !== "break" && bar < 64 || bar >= 76) {   // chorus 2 and the finale: the riff
      [[0, "ring"], [6, "mute"], [8, "mute"], [11, "ring"], [14, "up"]].forEach(([s, how], j, a) =>
        hit(bar, s, (a[j + 1]?.[0] ?? 16) - s, how === "ring" ? 1 : 0.72, { mute: how === "mute", up: how === "up" }));
    } else if (bar >= 24 && bar < 40) hit(bar, 0, 15.5, 0.75);   // chorus 1: a chord a bar, ringing
  }
}

// ── CHOIR SINES: verse tissue + break swell (the G pedal breathes) ────
const sineBuf = BUS("sine");
for (let bar = 0; bar < 96 && !BACH; bar++) {
  const s = SEC(bar);
  const nv = s.startsWith("verse") ? 3 : s.startsWith("pre") ? 4
    : s === "break" ? 5 : s === "finale" ? 4 : s.startsWith("chorus") ? 4 : 0;
  if (!nv) continue;
  const voices = CH[chord(bar)].slice(0, nv + 1);        // low root back — bass chords
  const swell = s === "break" ? 1.4 : 1;
  const n = Math.floor((BAR + 0.6) * SR);
  for (let vi = 0; vi < voices.length; vi++) {
    const f = 440 * 2 ** ((voices[vi] - 69) / 12);
    const g = 0.034 * (1 - vi * 0.12) * swell;
    sineTone(sineBuf, T(bar), n, f, g, 0.4, 0.55, 0.11 + 0.02 * vi, T(bar), 0.2);
  }
}

// a hand's dice: the same bar and choice always land the same way
const h01 = (...k) => { let h = 2166136261; for (const x of k) { h ^= Math.floor(x * 977) & 0xffff; h = Math.imul(h, 16777619) >>> 0; } return h / 4294967296; };

// ── --bach: THE PADS BREATHE (@jeffrey 2026-12-01: "less just squash pad chords in
// regularity"). A chord now rests as often as it sounds; when it sounds its voices
// come in one after another, it lasts one to two and a half bars, and its top
// voice often arrives a step high and falls onto the chord (a suspension) ──
const PAD_EXT = { C: [64, 67, 71, 74], F: [69, 72, 76, 79], G: [65, 69, 71, 74], Am: [67, 71, 72, 76], Dm: [65, 69, 72, 76] };
if (BACH) for (let bar = 0; bar < 96; ) {
  const sec = SEC(bar), verse = sec.startsWith("verse");
  const len = [1, 1.5, 2, 2.5][Math.floor(h01(bar, 1) * 4)];
  if (h01(bar, 2) < (verse ? 0.45 : sec === "break" ? 0 : 0.3)) { bar += 1; continue; }   // a rest
  // cooler colours (@jeffrey: "cooler tones / harmonics"): rootless 7ths and 9ths, not triads
  const voices = PAD_EXT[chord(bar)].slice(0, 2 + Math.floor(h01(bar, 3) * 3));
  const n = Math.floor((len * BAR + 0.8) * SR);
  voices.forEach((m, vi) => {
    const t = T(bar) + vi * (0.18 + 0.3 * h01(bar, 4, vi)) * BEAT, g = 0.03 * (1 - vi * 0.1) * (sec === "break" ? 1.4 : 1);
    const top = vi === voices.length - 1 && h01(bar, 5) < 0.5;
    if (top) {                                     // the suspension: a step over, then down onto the chord
      let up = m + 1; while (!DIAT.includes(((up % 12) + 12) % 12)) up++;
      const half = Math.floor(BAR * 0.5 * SR);
      sineTone(sineBuf, t, half + Math.floor(0.15 * SR), 440 * 2 ** ((up - 69) / 12), g, 0.5, 0.15, 0.11, t, 0.2);
      sineTone(sineBuf, t + BAR * 0.5, n - half, 440 * 2 ** ((m - 69) / 12), g, 0.12, 0.6, 0.11, t, 0.2);
    } else sineTone(sineBuf, t, n, 440 * 2 ** ((m - 69) / 12), g, 0.6, 0.7, 0.11 + 0.02 * vi, t, 0.2);
    // its harmonics, faint: the octave and the twelfth, each breathing at its own rate (a bell-organ shimmer)
    for (const [mul, hg, rate] of [[2, 0.22, 0.17], [3, 0.12, 0.23]])
      sineTone(sineBuf, t, n, mul * 440 * 2 ** ((m - 69) / 12), g * hg, 0.9, 0.9, rate + 0.03 * vi, t, 0.6);
  });
  bar += Math.ceil(len);
}

// ── --bach: THE GRAND, Mozart by way of Goodiepal (@jeffrey: "way more
// mozartian and goodipalian, tricky and playful"). The Salamander grand
// (fedac/native/samples/piano, CC0, Alexander Holm). The left hand keeps an
// Alberti bass on the swung eighths, but not every bar: some bars it breaks
// octaves, oom-pahs, holds, or stops. The right hand plays straight against it,
// a different figure each bar — a run up to a chord tone, a turn, an
// appoggiatura that leans and falls, a trill at the cadence, a leap, a toy
// stutter, a note thrown two octaves out of place, a chromatic poke, a rest ──
// --reveal: THE MORPH's waves. A blended band-limited wavetable per note — shape 0 is a
// sine, 1 a triangle, 2 a square (fractions blend neighbours) — struck like a hammer:
// a 2 ms attack, a held body that decays like a string, a short release
const MORPH = [[76, 0, 0], [78, 0.75, 0], [80, 0.85, 1], [82, 0.9, 2], [84, 0, 2]];   // [bar, amount, shape]
// THE ROLL (@jeffrey 2026-12-05: "the hammering piano could be more rolling sine waves for
// the 0:50 - 1:00 section"): through bars 22-27 the upright gives way to sines — a soft
// attack, a longer ring — and each chord is rolled upward through its voices, not struck
const rollAt = (bar, beat) => { if (!POP || bar < 22 || bar >= 28) return 0; const x = bar + beat / 4; return Math.max(0, Math.min(1, (x - 22) / 0.75, (28 - x) / 0.75)); };
const morphAt = (bar, beat) => {
  const ro = rollAt(bar, beat);
  if (ro > 0) return { amt: 0.88 * ro, shape: 0, roll: true };
  if (!REVEAL || bar < 76 || bar >= 84) return { amt: 0, shape: 0 };
  const x = bar + beat / 4;
  for (let k = 0; k + 1 < MORPH.length; k++) {
    const [a, A, S] = MORPH[k], [b, B, S2] = MORPH[k + 1];
    if (x >= a && x < b) { const f = (x - a) / (b - a); return { amt: b === 84 ? A : A + (B - A) * f, shape: S + (S2 - S) * f }; }
  }
  return { amt: 0, shape: 0 };
};
const waveNotes = new Map();
const waveNote = (m, beats, vel, shape, soft = false) => {
  const q = Math.round(shape * 4) / 4, key = `${m}:${beats}:${q}:${vel > 0.85 ? 1 : 0}:${soft ? 1 : 0}`;
  if (!waveNotes.has(key)) {
    const f = 440 * 2 ** ((m - 69) / 12), N = 2048, table = new Float32Array(N);
    const nh = Math.max(1, Math.floor(9000 / f));
    const amp = (h, s) => s === 0 ? (h === 1 ? 1 : 0) : s === 1 ? (h % 2 ? (((h - 1) / 2) % 2 ? -1 : 1) * 8 / (Math.PI * Math.PI * h * h) : 0) : (h % 2 ? 4 / (Math.PI * h) : 0);
    const lo = Math.floor(q), hi = Math.min(2, lo + 1), fr = q - lo;
    for (let h = 1; h <= nh; h++) {
      const a = (1 - fr) * amp(h, lo) + fr * amp(h, hi);
      if (!a) continue;
      for (let i = 0; i < N; i++) table[i] += a * Math.sin(2 * Math.PI * h * i / N);
    }
    let pk = 1e-9; for (const v of table) pk = Math.max(pk, Math.abs(v));
    const held = Math.round(beats * BEAT * SR), n = held + Math.round((soft ? 0.5 : 0.12) * SR), y = new Float32Array(n);
    const inc = f * N / SR, tau = (soft ? 0.7 : 0.25 + 0.25 * (1 - q / 2)) * SR, g = (soft ? 0.62 * Math.min(1, (m / 48) ** 2) : 0.62) / pk, atk = soft ? 0.018 : 0.002;   // soft: the low octaves kept out of the sub
    for (let i = 0, ph = 0; i < n; i++, ph += inc) {
      const env = Math.min(1, i / (atk * SR)) * Math.exp(-i / tau) * (i < held ? 1 : Math.exp(-(i - held) / ((soft ? 0.12 : 0.03) * SR)));
      y[i] = g * env * table[Math.floor(ph) % N];
    }
    waveNotes.set(key, y);
  }
  return waveNotes.get(key);
};
// THE FLUTES (@jeffrey 2026-12-05: "can some of the first notes before piano in first few
// bars be flutes that evolve to hammered piano, thatd be cute"): a flute made here, no
// sample — a breathy tone (the fundamental, a little 2nd and 3rd harmonic), air blown
// across it (noise band-passed at the note), a chiff on the attack, a vibrato that comes in
// late. The record opens on flutes alone; note by note the upright takes over, and by the
// sixth bar it is all hammers
const fluteNotes = new Map();
const fluteNote = (m, beats, vel) => {
  const key = `${m}:${beats.toFixed(2)}:${vel > 0.6 ? 1 : 0}`;
  if (!fluteNotes.has(key)) {
    const f = 440 * 2 ** ((m - 69) / 12), held = Math.round(beats * BEAT * SR), n = held + Math.round(0.18 * SR), y = new Float32Array(n);
    const w = 2 * Math.PI * f / SR, q = 14, al = Math.sin(w) / (2 * q), a0 = 1 + al, b0 = al / a0, a1 = -2 * Math.cos(w) / a0, a2 = (1 - al) / a0;
    let ph = 0, sd = 7 + m, x1 = 0, x2 = 0, y1 = 0, y2 = 0;
    for (let i = 0; i < n; i++) {
      const t = i / SR, vib = 1 + 0.006 * Math.min(1, Math.max(0, (t - 0.18) / 0.25)) * Math.sin(2 * Math.PI * 5.2 * t);
      ph += w * vib;
      sd = (sd * 1103515245 + 12345) & 0x7fffffff; const nz = sd / 0x3fffffff - 1;
      const air = b0 * nz - b0 * x2 - a1 * y1 - a2 * y2; x2 = x1; x1 = nz; y2 = y1; y1 = air;
      const env = Math.min(1, t / 0.045) * (i < held ? 1 - 0.25 * (i / held) : 0.75 * Math.exp(-(i - held) / (0.05 * SR)));
      const chiff = Math.exp(-t / 0.03);
      y[i] = env * (0.3 * (Math.sin(ph) + 0.22 * Math.sin(2 * ph) + 0.07 * Math.sin(3 * ph)) + (1.1 + 2.2 * chiff) * air);
    }
    fluteNotes.set(key, y);
  }
  return fluteNotes.get(key);
};
// --reveal: the riser's weapons (@jeffrey: "that quick piano arpeggiation up could be more
// explosive … some railgun sound there and glockenspiel … dings, bells")
const railBuf = BUS("rail"), dingBuf = BUS("ding"), fishL = BUS("fishL"), fishR = BUS("fishR"), flyOrbBuf = BUS("voxFly");
const MORPH_VERB_FROM = 75, morphSend = new Float32Array(Math.round(11 * BAR * SR));
const keysBuf = BUS("keys"), keysVerbBuf = BUS("keysverb");
if (BACH) {
  // reveal: the upright's layers already carry the dynamics; the gain only shades within a layer
  const play = REVEAL
    ? (t, m, beats, vel) => {
      // the solo opening (bars 0-4) is played out: harder hammers, more level
      const bar = Math.floor(t / BAR + 1e-6), beat = (t - bar * BAR) / BEAT;
      // A HOLE FOR "I'M A" (@jeffrey 2026-12-04: "the first 'i'm a' is hard to make out"):
      // "i'm a" fills each pass's first bar; the downbeat still lands, then the hammers
      // back off for the rest of that bar — the drop's (bar 8) most of all
      const hole = beat >= 0.4 ? ({ 8: 0.45, 24: 0.7, 76: 0.75, 84: 0.75 })[bar] ?? 1 : POP && bar === 9 && beat < 3.2 ? 0.6 : POP && bar === 10 ? 0.6 : 1;   // …and "flapping" (bar 10)   // …and under the first "butterfly" (bar 9)
      const solo = t < T(2) || t >= T(100), v = Math.min(1.3, vel * hole * dyn(bar, beat, "piano"));   // dynamics.mjs
      let y = uprightNote(m, beats, v);
      // ECLECTIC (@jeffrey 2026-12-04: "bring in some other real sampled pianos we have in
      // the intro, so it's more eclectic"): through the intro the bars pass between the real
      // pianos on hand — the Meta upright, the Salamander grand (fedac/native/samples/piano,
      // CC0, Alexander Holm), the grand as a honky-tonk (a second string 14 cents sharp and a
      // slapback, as an old bar piano's unisons drift), and the upright as an old record
      // (top end rolled off at 3 kHz, the pitch wowing) — and bar 5 trades note by note
      if (REVEAL && (bar < 8 || bar >= 100)) {
        // (then: "those piano sample changes are super weird … more one in every few chords,
        // like a glitch"): the upright plays; one chord in about four jumps to another piano
        // and back, each the same loudness as the upright it replaces
        const ck = Math.round(t * 4), hh = ((Math.sin(ck * 91.17) * 43758.5453) % 1 + 1) % 1;
        const kind = hh < 0.75 ? "up" : ["grand", "honky", "record"][Math.floor((hh - 0.75) * 12) % 3];
        const grand = () => { const g = pianoNote(m, beats), z = new Float32Array(g.length); for (let i = 0; i < g.length; i++) z[i] = g[i] * 0.5 * Math.min(1.2, v); return z; };
        const up = y, rms = (a) => { let e = 0; const n = Math.min(a.length, Math.round(0.4 * SR)); for (let i = 0; i < n; i++) e += a[i] * a[i]; return Math.sqrt(e / Math.max(1, n)) + 1e-9; };
        if (kind === "grand") y = grand();
        else if (kind === "honky") {
          const g = grand(), sharp = repitch(g, 2 ** (14 / 1200)), d = Math.round(0.072 * SR), z = new Float32Array(Math.max(g.length, sharp.length) + d);
          for (let i = 0; i < z.length; i++) z[i] = 0.7 * ((g[i] ?? 0) + (sharp[i] ?? 0)) + 0.25 * ((g[i - d] ?? 0));
          y = z;
        } else if (kind === "record") {
          const z = new Float32Array(y.length), k = 1 - Math.exp(-2 * Math.PI * 3000 / SR);
          let a = 0, b = 0, pos = 0;
          for (let i = 0; i < z.length; i++) {
            pos += 1 + 0.004 * Math.sin(2 * Math.PI * 0.55 * (t + i / SR));
            const j = Math.floor(pos), f = pos - j, x = (y[j] ?? 0) * (1 - f) + (y[j + 1] ?? 0) * f;
            a += k * (x - a); b += k * (a - b); z[i] = b * 1.1;
          }
          y = z;
        }
        if (kind !== "up") { const g = rms(up) / rms(y); y = y.map((v) => v * g); }
      }
      // (then: "the flutes should mix with piano in the start … maybe piano and a single flute …
      // then they mix … i like it but that was too much"): the upright plays every note as
      // before; ONE flute sings over it — only the chord's top note, three times a bar (after
      // each of the wallow's bass notes), held — and thins away into the piano by the march
      if (POP && (bar >= 100 || (bar >= 0 && bar < 3)) && PCS[chord(bar >= 100 ? bar - 100 : bar)]) {
        const ib = bar >= 100 ? bar - 100 : bar + 4, a = Math.max(0, Math.min(1, (7 - (ib + beat / 4)) / 4));
        const fch = chord(bar >= 100 ? bar - 100 : bar), fr = toneNear(48, fch), q = Math.round(beat * 2);
        if (a > 0 && m === toneNear(fr + 19, fch) && q % 3 === 1) {
          const fl = fluteNote(m, 1.3, v), out = new Float32Array(Math.max(y.length, fl.length));
          for (let i = 0; i < out.length; i++) out[i] = (y[i] ?? 0) + a * 0.4 * (fl[i] ?? 0);
          y = out;
        }
      }
      // THE RISER: in the break's last bar the hammering pitches up, an octave over the bar
      const cents = bar === 75 ? 1200 * Math.min(1, beat / 3) : 0;
      // WONKY (@jeffrey 2026-12-04: "around 1:09 or so the piano hammering could get wonkier,
      // more techno, sharper"): through the break each hammered note is knocked off true by
      // up to ±40 cents (its own amount), gated in sixteenths like a techno chord stab, and
      // its attack sharpened (the hammer's top end doubled)
      if (REVEAL && bar >= 72 && bar < 75) {
        const h = Math.sin((bar * 16 + beat * 4 + m) * 12.9898) * 43758.5453, wob = ((h - Math.floor(h)) * 2 - 1) * 40;
        y = repitch(y, 2 ** (wob / 1200));
        const z = new Float32Array(y.length), g16 = BEAT / 4 * SR, k = 1 - Math.exp(-2 * Math.PI * 2500 / SR);
        let lp = 0;
        for (let i = 0; i < y.length; i++) { lp += k * (y[i] - lp); const ph = (i % g16) / g16, gate = ph < 0.62 ? 1 : 0.08; z[i] = (y[i] + 1.0 * (y[i] - lp)) * gate; }
        y = z;
      }
      if (cents) y = repitch(y, 2 ** (cents / 1200));
      // THE MORPH: through the finale the upright turns into waves — sine, then triangle,
      // then square — and the room choir comes in on the pure upright again
      const mo = morphAt(bar, beat);
      if (mo.amt > 0) {
        const w = waveNote(m, mo.roll ? beats * 1.6 : beats, v, mo.shape, mo.roll), out = new Float32Array(Math.max(y.length, w.length));
        for (let i = 0; i < out.length; i++) out[i] = (1 - mo.amt) * (y[i] ?? 0) + mo.amt * (w[i] ?? 0);
        // as it goes square, the waves flange (@jeffrey 2026-12-04: "can the square waves have
        // more flange in them when they come in for the hammering"): a comb swept 1-7 ms on the
        // song's clock, so the sweep runs on through note after note, fed back on itself
        const fl = Math.max(0, Math.min(1, mo.shape - 1));
        if (fl > 0) {
          const fb = new Float32Array(out.length);
          for (let i = 0; i < out.length; i++) {
            const d = (1 + 6 * (0.5 + 0.5 * Math.sin(2 * Math.PI * 0.35 * (t + i / SR)))) * 0.001 * SR, j = i - d, j0 = Math.floor(j);
            const del = j0 >= 0 ? fb[j0] + (fb[j0 + 1] - fb[j0]) * (j - j0) : 0;
            fb[i] = out[i] + 0.7 * del;
            out[i] = out[i] + fl * 0.9 * del;
          }
        }
        y = out;
      }
      put(keysBuf, y, t, (solo ? 1.5 : 1) * 0.55 * (0.85 + 0.25 * v));
      // the morph's notes also feed a room (@jeffrey: "reverb the piano a bit on those
      // transformations"): summed here, reverberated once after the loop
      if (mo.amt > 0 || cents) {
        const at = Math.round((t - T(MORPH_VERB_FROM)) * SR), g = 0.55 * (0.85 + 0.25 * v);
        for (let i = 0; i < y.length && at + i < morphSend.length; i++) if (at + i >= 0) morphSend[at + i] += g * y[i];
      }
    }
    : (t, m, beats, vel) => put(keysBuf, pianoNote(m, beats), t, 0.32 * vel ** 1.6);
  const PCS = { C: [0, 4, 7], F: [5, 9, 0], G: [7, 11, 2], Am: [9, 0, 4], Dm: [2, 5, 9] };
  const pc = (m) => ((m % 12) + 12) % 12;
  const isTone = (m, ch) => PCS[ch].includes(pc(m));
  const stepD = (m, d) => { let x = m + d; while (!DIAT.includes(pc(x))) x += d; return x; };
  const toneNear = (m, ch, d = 1) => { let x = m; while (!isTone(x, ch)) x += d; return x; };
  const S16 = BEAT / 4;
  const pianoBars = REVEAL ? [100, 101, 102, 103, ...Array.from({ length: 96 }, (_, b) => b)] : Array.from({ length: 92 }, (_, b) => b + 4);
  for (const bar of pianoBars) {
    // reveal (@jeffrey 2026-12-04: "the breaks need to be more musically elaborate"):
    // between his passes the grand plays both hands in full, the G-pedal break too
    const busy = REVEAL && !sungBar(bar);
    if (inBreak(bar) && !busy) continue;
    const ch = chord(bar >= 100 ? bar - 100 : bar), phrase = bar % 8, sec = SEC(bar), verse = sec.startsWith("verse");
    const t0 = T(bar), loud = verse ? 0.7 : sec === "finale" ? 1 : 0.85;
    if (REVEAL) {
      // THE SYNTH IN THE BREAKBEAT (@jeffrey 2026-12-06: "the dnb is cool but maybe the piano
      // hammering there should go synth instead of piano, or be like more melodic, dance
      // around the percs", then: "that new melody is cool for the bridge but it should still
      // blend more with the piano hammering"; --no-dnb-synth is the plain upright). Bars 16-23
      // the upright keeps hammering, lighter and below G4, and the melody is its top voice:
      // each riff note is struck on the piano and doubled by a soft sine-triangle synth, so it
      // rises out of the hammering rather than sitting on it. The riff plays in the break's
      // holes — never the kick's 1 or the snare's 2 and 4. Bar A climbs the chord and flares
      // up an octave on its "a" of 3 (his "flap-PING" leap); bar B answers falling. It grows
      // over the eight bars, and the last climbs into chorus 1 and holds its top note.
      let dnbRiff = null;
      if (DNB && bar >= 16 && bar < 24 && !process.argv.includes("--no-dnb-synth")) {
        const k = bar - 16, ar = [toneNear(67, ch)];
        while (ar.length < 8) ar.push(toneNear(ar[ar.length - 1] + 1, ch));
        const A = [[2, 1, 0.35], [3, 2, 0.35], [6, 3, 0.6], [8, 2, 0.35], [9, 3, 0.35], [11, 5, 0.75], [14, 4, 0.5]];
        const B = [[2, 4, 0.35], [3, 3, 0.35], [6, 2, 0.6], [8, 1, 0.75], [11, 0, 0.35], [14, 1, 0.35], [15, 2, 0.35]];
        const LAST = [[2, 1, 0.3], [3, 2, 0.3], [5, 3, 0.3], [6, 4, 0.3], [7, 5, 0.3], [8, 7, 3.5]];
        dnbRiff = { floor: ar[0], lift: 0.75 + 0.25 * k / 7, notes: (bar === 23 ? LAST : k % 2 ? B : A).map(([s16, i, len]) => [s16, ar[i], len]) };
      }
      // THE HAMMERED UPRIGHT, all the way through (@jeffrey 2026-12-04: "i love the
      // hammering", "keep the piano throughout", the opening shouldn't be "so
      // cacophonous", and the hammering can "sidechain / dip the vocals to give them
      // more texture together"). The chord struck by hand: each strike early or late by
      // up to 12 ms, its weight wobbling, the right hand rolling in 6-18 ms after the
      // left, beats heavier than off-beats. Every on-beat strike writes an hduck, which
      // the lead and the choir ride (curve "hammer").
      const r = toneNear(48, ch), top = [r - 12, r, toneNear(r + 15, ch), toneNear(r + 19, ch), r + 24];
      const E8 = [0, 0.5, 1, 1.5, 2, 2.5, 3, 3.5], RUSH = [0, 0.5, 1, 1.5, 2, 2.25, 2.5, 2.75, 3, 3.25, 3.5, 3.75];
      const sungNow = sungBar(bar);
      let steps = E8, voicing = top, vel = () => 0.82, dip = 0.22;
      if (bar < 8 || inBreak(bar)) {                  // the hammering: the record opens on it ("just start with
        const b0 = bar < 8 ? 0 : 72, len = bar < 8 ? 8 : 4;   // the main rhythm"), soft and growing into the drop
        steps = bar === b0 + len - 1 ? RUSH : E8;
        if (bar < 4) voicing = top.slice(0, 4);
        const v0 = bar < 8 ? 0.34 : 0.58;             // the break keeps its weight ("shouldn't dip so hard")
        vel = (b) => v0 + (1.02 - v0) * ((bar - b0 + b / 4) / len) ** 1.4; dip = 0;
      } else if (bar >= 84 && bar < 92) {              // the room choir: full hands under 128 voices
        vel = () => 0.8; dip = 0;
      } else if (bar >= 92 && bar < 95) {
        // THE GRAND (@jeffrey 2026-12-04: "grand piano hammering at the end there that sort of
        // turns into toy piano"): the bedroom opens hammering, big — the chord with two
        // octaves under it, the hands rushing — and lets go bar by bar until the toy piano
        // takes over from Prutti's last line
        voicing = [...new Set([r - 24, r - 12, ...top])].sort((p, q) => p - q);
        vel = (b) => Math.max(0.5, 1.05 - 0.17 * (bar - 92) - 0.03 * b); dip = 0; steps = RUSH;
      } else if (bar >= 92) {                          // the bedroom: a soft hand to the end
        voicing = top.slice(0, 4); vel = () => 0.5 - 0.03 * (bar - 95); dip = 0.18;
      } else if (sungNow) {                            // under his voice: a middle touch, no top octave
        voicing = top.slice(0, 4); vel = () => (sec === "finale" ? 0.74 : 0.64); dip = 0.3;
      } else if (phrase === 7) steps = RUSH;           // between passes a layer harder, rushing at the turn
      // THE DROP STEPS UP (@jeffrey 2026-12-04: "the thickness of piano hammering dies too
      // fast for the drop … i like the power it has … MORE powerful for the drop … and step
      // UP there … beyond what the listener thought was possible"). For four bars from each
      // door (8, 76): the march's chord with an octave under it and the chord again an octave
      // over, a second upright doubling the top a hair behind, the first bar in sixteenths,
      // the hammers at full weight and only slowly giving way to his voice
      // KEEP BUILDING (@jeffrey 2026-12-04: "the way the chords build up — keep building up
      // after the drop"): from the drop to the end of chorus 1, and from the finale into the
      // room, the hands keep growing — the low octave joins, then chord tones above, the
      // hammers harder, the rhythm rushing into more of the turns
      const grow = bar >= 8 && bar < 32 ? (bar - 8) / 24 : bar >= 76 && bar < 92 ? (bar - 76) / 16 : null;
      if (grow != null) {
        const base = vel, extra = [];
        if (grow > 0.15) extra.push(r - 24);
        if (grow > 0.4) extra.push(toneNear(r + 28, ch));
        if (grow > 0.65) extra.push(toneNear(r + 31, ch));
        if (grow > 0.85) extra.push(r + 36);
        voicing = [...new Set([...voicing, ...extra])].sort((a, b) => a - b);
        vel = (b) => Math.min(1.2, base(b) * (1 + 0.4 * grow));
        if (grow > 0.5 && phrase % 2 === 1) steps = RUSH;
      }
      // REGISTER: while the call is up there (bars 16-21) the piano gives up its top octave
      if (bar >= 16 && bar < 22) voicing = voicing.filter((m) => m <= r + 19);
      const dk = [8, 76].map((d) => bar - d).find((x) => x >= 0 && x < 4);
      const drop = dk != null;
      if (drop) {
        voicing = [r - 24, ...top, toneNear(r + 28, ch), toneNear(r + 31, ch)];
        steps = dk === 0 ? RUSH : E8;
        vel = (b) => 1.15 - 0.1 * (dk + b / 4);
        dip = 0.34;                                    // and room for his voice ("comes in too quiet in the drop")
      }
      if (bar < 8 || bar >= 100) {
        // twelve intro bars: the four composed past the end (100-103) play first
        const ib = bar >= 100 ? bar - 100 : bar + 4;
        // THE INTRO, A HAMMERED MARCH (@jeffrey 2026-12-04: "a hammering marching thing
        // that it all rolls into"; a full Bach invention on top "went too far"). The chord
        // struck on every eighth, marching — 1 and 3 heaviest, 2 and 4 next, the offbeats
        // lighter — growing linearly into the drop, the last bar rolling into sixteenths.
        // The counterpoint is only a secret: a quiet inner line on dotted eighths, three
        // against the march's two, from bar 4.
        const e = (x) => (ib + x / 4) / 12, march = (x) => (x % 2 === 0 ? 1 : x % 1 === 0 ? 0.9 : 0.72);
        const at = (x, k, sd) => t0 + x * BEAT - 0.008 * e(x) + (h01(bar, sd, k) - 0.5) * 0.02;
        const voicing = ib < 6 ? top.slice(0, 4) : top;
        // a BANG to open (@jeffrey: "start off with a bang") — the whole chord, a low
        // octave under it, left to ring
        // (the opening chord is gone: "the opening bar should be quiet … skip that initial hammer")
        if (ib < 6) {
          // …then it WALLOWS, waltzy ("from a waltzy kind of thing wallowing into that
          // hammering"): the eighths grouped 3+3+2 against the bar, bass on each group's
          // one, the chord leaning late on the others — the lean shrinking bar by bar
          // until it locks into the march at bar 4
          const lean = 0.045 * (1 - ib / 6);
          [0, 1, 2, 3, 4, 5, 6, 7].forEach((q, k) => {
            const one = q === 0 || q === 3 || q === 6, x = q / 2;
            const t = t0 + x * BEAT + (one ? 0 : lean * (q % 3 === 2 ? 1.4 : 1)) + (h01(bar, 740, k) - 0.5) * 0.016;
            const v = (0.38 + 0.07 * ib) * (one ? 1 : 0.7) * (0.92 + 0.16 * h01(bar, 741, k));
            if (one) { play(t, r - 12, 1, v); play(t + 0.004, r, 1, v * 0.9); }
            else voicing.slice(2).forEach((m, j) => play(t + 0.008 * j, m, 0.5, v));
          });
          continue;
        }
        (ib === 11 ? RUSH : E8).forEach((x, k) => {
          const v = (0.3 + 0.75 * e(x)) * march(x) * (0.93 + 0.14 * h01(bar, 710, k)), t = at(x, k, 711);
          voicing.forEach((m, j) => play(t + (j < 2 ? 0 : 0.005 + 0.01 * h01(bar, 712 + j, k)), m, 0.42, v * (j < 2 ? 1 : 0.85)));
        });
        if (ib >= 7 && ib < 11) {
          const from = (3 - ((ib * 4) % 3)) % 3 * 0.25;
          let m = toneNear(r + 12, ch), k = 0;
          for (let x = from; x < 4 - 1e-6; x += 0.75, k++) {
            play(at(x, k, 731) + 0.012, m, 0.8, (0.32 + 0.2 * e(x)));
            m = k % 2 === 0 ? stepD(stepD(m, 1), 1) : stepD(m, -1);
            if (m > r + 24) m -= 12;
          }
        }
        continue;
      }
      if (dnbRiff) {
        // the hammering under the melody: eighths, lighter, and nothing at or above the riff's floor
        voicing = voicing.filter((m) => m < dnbRiff.floor); steps = E8;
        const hv = vel; vel = (b) => 0.62 * hv(b);
        for (const [s16, m, len] of dnbRiff.notes) {
          const at = t0 + s16 * S16, v = (s16 % 4 === 2 ? 1 : 0.85) * dnbRiff.lift * (len > 1 ? 0.75 : 1);
          play(at, m, Math.max(len, 0.5), 0.95 * v);
          put(keysBuf, waveNote(m, len, 0.9, 0.75), at + 0.003, 0.24 * v);
        }
      }
      if (bar === 8 || bar === 76) [r - 24, ...top, toneNear(r + 28, ch)].forEach((m, j) => play(t0 + 0.004 * j, m, 3, 1.2));   // the drop
      if (bar === 95) {                           // the last bar: one soft chord, then C left to ring
        top.slice(0, 4).forEach((m, j) => play(t0 + 0.01 * j, m, 2, 0.58));
        [36, 48, 52, 55, 60].forEach((m, j) => play(T(96) + 0.012 * j, m, 6, 0.64));   // the last chord, heard
      }
      else steps.forEach((b, k) => {
        const on = b % 1 === 0, v = vel(b) * (on ? 1 : 0.8) * (0.9 + 0.2 * h01(bar, 700, k));
        const quant = bar >= 76 && bar < 84;          // the morph is quantized: machines don't slop
        const at = t0 + b * BEAT + (quant ? 0 : (h01(bar, 701, k) - 0.5) * 0.024);
        const roll = rollAt(bar, b);                  // the roll: each voice 17 ms after the one under it, up on the beat and down off it
        voicing.forEach((m, j) => play(at + (roll ? roll * 0.017 * (on ? j : voicing.length - 1 - j) : 0) + (quant || j < 2 ? 0 : 0.006 + 0.012 * h01(bar, 702 + j, k)), m, steps.length > 4 ? 0.42 : 0.9, v * (j < 2 ? 1 : 0.85)));
        if (drop && dk === 0) voicing.slice(-3).forEach((m, j) => play(at + 0.009 + 0.004 * j, m, 0.4, v * 0.7));   // the second upright
        if (dip && !JS) SCORE.push(`hduck ${at.toFixed(4)} ${(on ? dip : dip * 0.5).toFixed(3)} 0.08`);
      });
      continue;
    }
    // LEFT HAND
    const root = toneNear(48, ch), third = toneNear(root + 3, ch), fifth = toneNear(root + 6, ch);
    if (POCKET && !busy) {
      // Leave the words exposed. The piano changes from a two-note shell
      // to a wider chord; only the final chorus gets an octave answer.
      if (PRISM) {
        // The upper hand releases early to leave space for the sung line.
        // Push the second chord of each pair into the downbeat.
        const push = bar % 2 ? -0.25 * BEAT : 0.014;
        if (!verse || bar % 2 === 0) {
          play(t0 + push, root, verse ? 1.8 : 2.8, 0.55);
          play(t0 + push + (bar % 4 ? 0.036 : 0.018), third + 12, 1.55, 0.46);
          if (!verse) play(t0 + push + 0.048, fifth + 12, 1.9, 0.49);
        }
        if (sec === "finale" && bar % 2 === 1) play(t0 + 2.75 * BEAT, root + 24, 0.55, 0.54);
        continue;
      }
      const held = verse ? 2.5 : 3.5;
      if (!verse || bar % 2 === 0) {
        play(t0, root, held, 0.53);
        play(t0 + 0.012, third + 12, held, 0.48);
        if (!verse) play(t0 + 0.022, fifth + 12, held, 0.46);
      }
      if (sec === "finale" && bar % 2 === 1)
        play(t0 + 3 * BEAT, root + 24, 0.7, 0.53);
      continue;
    }
    const lh = Math.floor(h01(bar, 10) * 6);
    if (lh <= 2) [root, fifth, third, fifth, root, fifth, third, fifth].forEach((m, k) =>            // Alberti
      play(t0 + Math.floor(k / 2) * BEAT + (k % 2 ? SWING * BEAT : 0), m, 0.45, loud * (k % 2 ? 0.45 : 0.55)));
    else if (lh === 3) [0, 1, 2, 3].forEach((b) => play(t0 + b * BEAT, b % 2 ? root : root - 12, 0.6, loud * 0.55));   // broken octaves
    else if (lh === 4) [0, 1, 2, 3].forEach((b) => b % 2                                                                  // oom-pah
      ? [third, fifth].forEach((m) => play(t0 + b * BEAT, m, 0.4, loud * 0.4)) : play(t0 + b * BEAT, root - 12, 0.8, loud * 0.55));
    else if (h01(bar, 11) < 0.6) [root - 12, fifth, third + 12].forEach((m, k) => play(t0 + k * 0.03, m, 3.5, loud * 0.45));   // held
    // RIGHT HAND, around C5–E6, straight sixteenths against the swing
    const home = toneNear(72 + Math.floor(h01(bar, 12) * 8), ch);
    const fig = phrase === 7 ? "trill" : ["run", "turn", "appog", "leap", "stutter", "displace", "poke", "rest", "run", "turn"][Math.floor(h01(bar, 13) * 10)];
    const at = (s16) => t0 + s16 * S16;
    const v = (k) => loud * (0.55 + 0.25 * h01(bar, 20, k));
    if (fig === "run") {                       // up the scale in sixteenths, landing on a chord tone on three
      const target = toneNear(home + 7, ch); let m = target, line = [];
      for (let k = 0; k < 7; k++) { line.unshift(m); m = stepD(m, -1); }
      line.forEach((x, k) => play(at(1 + k), x, 0.3, v(k))); play(at(8), target, 1.5, v(9) * 1.1);
    } else if (fig === "turn") {               // upper neighbour, the note, lower neighbour, the note — then hold
      [stepD(home, 1), home, stepD(home, -1), home].forEach((x, k) => play(at(4 + k), x, 0.3, v(k)));
      play(at(8), toneNear(stepD(home, 1), ch), 2, v(5));
    } else if (fig === "appog") {              // leans on the step over the chord tone, falls to it
      const lean = stepD(home, 1);
      play(at(0), lean, 1.6, v(0) * 1.15); play(at(8), home, 1.8, v(1) * 0.7);
    } else if (fig === "trill") {              // the cadential trill, ending in a turn
      for (let k = 0; k < 10; k++) play(t0 + 2 * BEAT + k * S16 / 2, k % 2 ? stepD(home, 1) : home, 0.2, v(k) * 0.8);
      play(at(13), stepD(home, -1), 0.3, v(11)); play(at(14), home, 1, v(12));
    } else if (fig === "leap") {               // a broken chord thrown upward two octaves
      [0, 1, 2, 3, 4, 5].forEach((k) => play(at(2 * k), toneNear(home - 12 + k * 4, ch), 0.5, v(k)));
    } else if (fig === "stutter") {            // a toy: one note four times, then it jumps
      [0, 1, 2, 3].forEach((k) => play(at(4 + k), home, 0.2, v(k) * (0.6 + 0.1 * k)));
      play(at(10), home + 12, 1, v(6));
    } else if (fig === "displace") {           // a little tune with one note two octaves away
      const line = [home, stepD(home, 1), toneNear(stepD(home, 2), ch), stepD(home, 1)];
      line.forEach((x, k) => play(at(4 * k), k === 2 ? x + 24 : x, 0.8, v(k)));
    } else if (fig === "poke") {               // a chromatic neighbour, prodded twice
      play(at(4), home - 1, 0.3, v(0)); play(at(5), home, 0.6, v(1)); play(at(10), home - 1, 0.3, v(2)); play(at(11), home + 12, 1, v(3));
    }
    // "rest": the right hand says nothing this bar
  }
}

// ── --bach: THE TONES PLAY WITH ONE ANOTHER (@jeffrey: "between voices
// arpeggiating and stepping around, like they play with one another").
// Over verse 1, chorus 1 and verse 2, above his voice, three tones —
// glockenspiel, kalimba, vibraphone — pass the bar's extended chord (maj9,
// m9, 9) between them: one runs up it and the other steps down in answer,
// or they trade it note for note, or one holds the ninth while the other
// turns round it ─────────────────────────────────────────────────────────
if (BACH && !POCKET) {
  const EXT = { C: [0, 4, 7, 11, 14], F: [5, 9, 12, 16, 19], G: [7, 11, 14, 17, 21], Am: [9, 12, 16, 19, 23], Dm: [2, 5, 9, 12, 16] };
  const VO = [["glockenspiel", 0.34], ["kalimba", 0.42], ["vibraphone_off", 0.36]];
  const tone = (who, t, m, beats, g = 1) => mar({ startSec: t, midi: m, durSec: beats * BEAT, gain: VO[who][1] * g * gateAt(t), preset: VO[who][0], decayMul: 0.7 }, glockBuf);
  const trip = (bar, k) => T(bar) + k * BEAT / 3;                 // eighth-note triplets, twelve a bar
  for (let bar = 8; bar < 56; bar++) {
    const ext = EXT[chord(bar)].map((x) => 72 + x), a = Math.floor(h01(bar, 30) * 3), b = (a + 1 + Math.floor(h01(bar, 31) * 2)) % 3;
    const pat = Math.floor(h01(bar, 32) * 4), lift = h01(bar, 33) < 0.3 ? 12 : 0;
    if (pat === 0) {                     // one runs up the chord, the other steps down in answer
      ext.forEach((m, k) => tone(a, trip(bar, k), m + lift, 0.5, 0.8 + 0.05 * k));
      let m = ext.at(-1) + lift; for (let k = 0; k < 5; k++) { m = (() => { let x = m - 1; while (!DIAT.includes(((x % 12) + 12) % 12)) x--; return x; })(); tone(b, trip(bar, 6 + k), m, 0.5, 0.9 - 0.08 * k); }
    } else if (pat === 1) {              // they trade it note for note, up and back down
      const line = [...ext, ...ext.slice(1, -1).reverse()];
      line.forEach((m, k) => tone(k % 2 ? b : a, trip(bar, k + 2), m + (k % 2 ? 0 : lift), 0.4, 0.75));
    } else if (pat === 2) {              // one holds the ninth; the other turns round the third under it
      tone(a, T(bar), ext[4] + lift, 3.5, 0.7);
      const third = ext[1];
      [third + 2, third, third - 1, third, third + 5].forEach((m, k) => tone(b, T(bar) + (1 + k * 0.5) * BEAT, m, 0.45, 0.8));
    } else if (h01(bar, 34) < 0.5) {     // a short call, a shorter reply, then quiet
      tone(a, trip(bar, 3), ext[2] + lift, 0.6); tone(a, trip(bar, 4), ext[3] + lift, 0.9);
      tone(b, trip(bar, 7), ext[3] - 12, 0.6, 0.8);
    }
  }
}

if (LEAN) {   // the close: one held C chord that releases cleanly after the cadence
  const n0 = Math.floor((2 * BAR + 1.3) * SR);
  for (const [vi, m] of [48, 55, 60, 64, 67, 72].entries())
    sineTone(sineBuf, T(96), n0, 440 * 2 ** ((m - 69) / 12), 0.05 * (1 - vi * 0.08), 0.5, 1.1, 0, 0, 0);
}

// ── DOORS: click rushes + reverse bells at the act doors ──────────────
const clickBuf = BUS("click"), bellBuf = BUS("bell");
const rush = (door, gain, n = 9, span = 1.25) => {
  if (PAIRED) return;
  for (let i = 0; i < n; i++) {
    const frac = (i / (n - 1)) ** 1.6;
    put(clickBuf, S["click-door"], T(door) - span * (1 - frac) - 0.02, gain * (0.5 + 0.5 * frac));
  }
};
rush(8, 0.07, 7); rush(24, 0.10); rush(40, 0.07, 7);
rush(56, 0.10); rush(72, 0.08); rush(76, 0.11, 12, 1.6); rush(96, 0.06, 6, 1.5);
for (const [door, g] of [[24, 0.45], [56, 0.45], [76, 0.5]])
  put(bellBuf, S["reverse-bell"], T(door) - S["reverse-bell"].length / SR, g);

// ── THE VOICE: lead bus + group unison + stretched butterfly choir ───
const voxStem = BUS("vox");
const choirStem = BUS("choir");
// --reveal: one bus per harmony voice, each seated on its own (see SEATS)
let harmBufs = [];
// --reveal: THE ROOM CHOIR — 128 voices for the last pass, spread over eight buses
const ROOM_SEATS = REVEAL ? [-40, 40] : [];   // roomL, roomR: the choir is panned voice by voice inside them
const roomBufs = ROOM_SEATS.map((_, j) => BUS(`room${j}`));
// --reveal: the call sits inside the field at ±24 (at ±46 it widened the record 10 dB)
// --reveal: the screams — centre, either ear, an octave under (seated after the voice)
const scrC = BUS("scrC"), scrL = BUS("scrL"), scrR = BUS("scrR"), scrO = BUS("scrO");
// --reveal: the two friends on the call, one in each ear
const adL = BUS("adL"), adR = BUS("adR"), wgStampBuf = BUS("adStamp");
const haloStem = BUS("halo");
const PY = `${REPO}/pop/.venv/bin/python`;
// aesthetivox is the chain (lane law) — prefer the note-locked retimed
// stem when it exists; sacredvox is the fallback preview voice
const VOXF = process.env.IMAB_VOX ? resolve(process.env.IMAB_VOX)
  : existsSync(`${OUT}/imab-aesthetivox-retimed.wav`)
    ? `${OUT}/imab-aesthetivox-retimed.wav` : `${OUT}/imab-sacredvox.wav`;
let haveVox = existsSync(VOXF);
if (haveVox && !BACH) {
  // lead bus: high-pass the rumble, presence for listenability, one
  // gentle 2:1 so the phrase sits level on the wall
  const leadF = `${WORK}/hb-lead.wav`;
  sh("ffmpeg", ["-hide_banner", "-loglevel", "error", "-y", "-i", VOXF,
    "-af", VLEAN
      // floated: un-boxed low mids, gentler presence, air on top, lighter squeeze
      ? "highpass=f=110,equalizer=f=320:t=q:w=1.2:g=-2.5,equalizer=f=3000:t=q:w=1.4:g=1.5," +
        "treble=g=3:f=9000,acompressor=threshold=0.22:ratio=1.6:attack=14:release=190:makeup=1.15"
      : "highpass=f=90,equalizer=f=3000:t=q:w=1.4:g=2.5," +
        "acompressor=threshold=0.25:ratio=2:attack=12:release=160:makeup=1.2",
    "-ar", String(SR), "-ac", "1", leadF]);
  // PLAIN: the eased note-lock at half-time (one uniform ×2, formants kept),
  // de-harshed and barely squeezed — slow, smooth, in front
  const plainF = `${WORK}/hb-lead-plain.wav`;
  // --bach shares PLAIN's lead: the whole line sung straight through, half-time
  const DRAWN = PLAIN || BACH;
  if (DRAWN) {
    const src = existsSync(`${OUT}/imab-aesthetivox-eased-retimed.wav`) ? `${OUT}/imab-aesthetivox-eased-retimed.wav` : VOXF;
    sh("rubberband", [...(BACH ? ["-3"] : ["-c", "6"]), "-t", "2.0", "-F", "-q", src, `${WORK}/hb-plain-str.wav`]);
    sh("ffmpeg", ["-hide_banner", "-loglevel", "error", "-y", "-i", `${WORK}/hb-plain-str.wav`,
      "-af", "highpass=f=100,equalizer=f=300:t=q:w=1.2:g=-2,equalizer=f=6500:t=q:w=2:g=-2.5," +
        "treble=g=1.5:f=10000,acompressor=threshold=0.2:ratio=2:attack=25:release=250:makeup=1.2",
      "-ar", String(SR), "-ac", "1", plainF]);
  }
  const vox = readF32(DRAWN ? plainF : leadF);
  // VLEAN: no voice in the way in — the lead's first full phrase is chorus 1
  const LEAD_DOORS = PLAIN ? [0, 16, 32, 48, 76] : BACH ? [8, 24, 40, 56, 76] : VLEAN ? [24, 56, 76] : CHORUS_DOORS;
  for (const door of LEAD_DOORS) put(voxStem, vox, T(door), 1);
  // VLEAN: the first vocal (verse 1 + pre 1 word events) is cut from an EASED
  // note-lock of the same take (lyrictrack IMAB_LOCK_TAG=eased), high-passed
  // and aired, no presence push — quiet, airy, legible
  const EASED = `${OUT}/imab-aesthetivox-eased-retimed.wav`;
  const airyF = `${WORK}/hb-lead-airy.wav`;
  const haveAiry = VLEAN && existsSync(EASED);
  if (haveAiry)
    sh("ffmpeg", ["-hide_banner", "-loglevel", "error", "-y", "-i", EASED,
      "-af", "highpass=f=130,equalizer=f=300:t=q:w=1.2:g=-2,treble=g=3.5:f=8500," +
      "acompressor=threshold=0.2:ratio=1.6:attack=15:release=200:makeup=1.1",
      "-ar", String(SR), "-ac", "1", airyF]);

  // the GROUP: every regulated set take doubles the lead at the doors,
  // slightly eager/late — a room of people saying it together
  const allSets = readdirSync(OUT).filter((f) => /^imab-set-.*\.wav$/.test(f));
  // VLEAN: lead plus at most ONE set (choir is off until the sets are checked),
  // and only from the second chorus on
  const sets = PLAIN || BACH ? [] : VLEAN ? allSets.slice(0, 1) : allSets;
  const LEAN_SET = sets[0] ? /^imab-set-(.+)\.wav$/.exec(sets[0])[1] : null;
  for (const [si, f] of sets.entries())
    for (const door of (VLEAN ? [56, 76] : CHORUS_DOORS))
      put(voxStem, readF32(`${OUT}/${f}`), T(door) + (si % 2 ? 0.014 : -0.011), VLEAN ? 0.3 : 0.45);
  // --bach: four of his other performances, drawn out the same way, sing
  // the choruses with him
  if (BACH) for (const [si, f] of allSets.slice(0, 4).entries()) {
    const out = `${WORK}/hb-set2x-r3-${si}.wav`;
    if (!existsSync(out)) sh("rubberband", ["-3", "-t", "2.0", "-F", "-q", `${OUT}/${f}`, out]);
    if (existsSync(out)) for (const door of [24, 56, 76])
      put(voxStem, readF32(out), T(door) + (si % 2 ? 0.014 : -0.011), 0.22);
  }

  // ── THE WORD SCORE: pop/imab/vocal-score.json places single words
  // and phrases anywhere on the grid — placement, duration (stretch),
  // pitch, and harmony stacks are all playable. Timings come from
  // lyrictrack's syllable boundaries against the retimed stem ────────
  const LYR = `${OUT}/imab-sacredvox.lyrics.json`;
  const SCOREF = resolve(HERE, "../vocal-score.json");
  if (existsSync(LYR) && existsSync(SCOREF)) {
    const syl = JSON.parse(readFileSync(LYR, "utf8")).syllables;
    const findSyl = (spec) => {
      const [label, nth] = spec.split("#");
      const hits = syl.filter((x) => x.label === label);
      return hits[Number(nth ?? 0)] ?? null;
    };
    // other takes as word sources: take:<id>:<text>[#n] slices the
    // regulated set take (his own performances only — third-party
    // corpus audio never ships)
    const takeWords = {};
    for (const f of readdirSync(OUT))
      if (/^imab-set-(.+)-words\.json$/.test(f))
        takeWords[/^imab-set-(.+)-words\.json$/.exec(f)[1]] =
          JSON.parse(readFileSync(`${OUT}/${f}`, "utf8"));
    const ensureTakeWords = (id) => {                  // whisper, never guess
      if (takeWords[id]) return true;
      const wav = `${OUT}/imab-set-${id}.wav`;
      if (!existsSync(wav)) return false;
      const out = `${OUT}/imab-set-${id}-words.json`;
      sh("node", [`${REPO}/pop/bin/whisper-words.mjs`, wav, "--out", out]);
      if (!existsSync(out)) return false;
      takeWords[id] = JSON.parse(readFileSync(out, "utf8"));
      return true;
    };
    const sliceCache = {};
    // --bach stretches on rubberband's R3 engine (-3): long stretches stay
    // smooth where R2 smears them into phasey air
    const R3 = BACH ? ["-3"] : [];
    const wordKey = (fromMs, toMs, stretch, pitch, srcWav) =>
      `${fromMs}-${toMs}-${stretch}-${(+pitch).toFixed(2)}-${srcWav.replace(/[^a-z0-9]/gi, "").slice(-24)}${BACH ? "-r3" : ""}`;
    const wordWav = (fromMs, toMs, stretch, pitch, srcWav = leadF) => {
      const key = wordKey(fromMs, toMs, stretch, pitch, srcWav);
      if (sliceCache[key]) return sliceCache[key];
      const t0 = Math.max(0, fromMs / 1000 - 0.04);
      const t1 = toMs / 1000 + 0.08;
      const dur = t1 - t0;
      const cut = `${WORK}/hb-w-${key}.wav`;
      if (!existsSync(cut)) {
        const raw = `${WORK}/hb-wraw-${key}.wav`;
        sh("ffmpeg", ["-hide_banner", "-loglevel", "error", "-y",
          "-i", srcWav, "-af",
          `atrim=start=${t0.toFixed(3)}:end=${t1.toFixed(3)},asetpts=PTS-STARTPTS,` +
          `afade=t=in:d=0.02,afade=t=out:st=${Math.max(0, dur - 0.07).toFixed(3)}:d=0.07`,
          "-ar", String(SR), "-ac", "1", raw]);
        if (stretch !== 1 || pitch !== 0)
          sh("rubberband", [...R3, "-t", String(stretch), "-p", String(pitch), "-F", "-q", raw, cut]);
        else sh("cp", [raw, cut]);
      }
      return (sliceCache[key] = existsSync(cut) ? readF32(cut) : null);
    };
    // ── THE PITCH GATE: measured, never guessed. Every pitched layer
    // measures its source (cached f0 beside the stem, else pyin), snaps
    // the target to the nearest chord tone at that bar, renders the
    // exact fractional shift, VERIFIES the render, and corrects once if
    // the residual exceeds 30 cents ──────────────────────────────────
    const WG = `${HERE}/wordgate.py`;
    const CHORD_PCS = { C: [0, 4, 7], F: [5, 9, 0], G: [7, 11, 2], Am: [9, 0, 4], Dm: [2, 5, 9] };
    const midiCache = {};
    const measure = (args) => {
      const key = args.join("|");
      if (key in midiCache) return midiCache[key];
      const r = spawnSync(PY, [WG, ...args], { encoding: "utf8" });
      const v = parseFloat(r.stdout);
      return (midiCache[key] = Number.isFinite(v) ? v : null);
    };
    const snapToChord = (raw, ch) => {
      const pcs = CHORD_PCS[ch] ?? CHORD_PCS.C;
      let best = Math.round(raw), bd = 99;
      for (let off = -3; off <= 3; off++) {
        const cand = Math.round(raw) + off;
        if (!pcs.includes(((cand % 12) + 12) % 12)) continue;
        if (Math.abs(cand - raw) < bd) { bd = Math.abs(cand - raw); best = cand; }
      }
      return best;
    };
    const gate = { ok: 0, corrected: 0, missed: 0 };
    const score = JSON.parse(readFileSync(SCOREF, "utf8"));
    let placed = 0;
    // VLEAN: the ANGEL PAD — held chords built from his own hook syllables
    // (long formant-kept stretches, snapped to chord tones by the pitch gate)
    const angelAt = (bars, gain, stretch = 6) => bars.map((b, i) => ({ src: i % 2 ? "word:fly" : "word:room",
      bar: b, beat: 1, stretch, pitch: 12, harm: [4, 7], gain }));
    // --bach: more angels — his hook syllables held long an octave up, in
    // triads, through the way in, verse 2, chorus 2, the break and the finale
    // --bach: THE CHORALE — every bar a five-voice chord sung from his own
    // utterances (room, fly, guys, i'm), each held five times its length, the
    // voices on the chord's open voicing (CH), every one through the pitch gate
    const CHORALE_V4 = ["v4:imab-ooh-hum#0", "v4:imab-room-warm#0", "v4:imab-ooh-gentle#1", "v4:imab-im-warm#0",
      "v4:imab-ooh-sing#1", "v4:imab-room-sing#2", "v4:imab-ooh-warm#1", "v4:imab-im-hum#2"];
    // voiced syllables only — a held f or s turns to hiss
    const CHORALE_SYL = ["word:room", "word:i'm", "word:my", "word:room"];
    // close, warm voicings between A2 and C5 (no voice shifted far from where he sang)
    const CHORALE_V = { C: [48, 55, 64, 67, 72], F: [53, 60, 65, 69, 72], G: [47, 55, 62, 67, 71],
      Am: [45, 57, 64, 69, 72], Dm: [50, 57, 62, 65, 69] };
    const choraleGain = (b) => b < 8 ? 0.4 : SEC(b) === "break" ? 0.65 : SEC(b).startsWith("verse") ? 0.3
      : SEC(b) === "finale" ? 0.45 : SEC(b).startsWith("pre") ? 0.38 : 0.4;
    const ANGEL = BACH ? [
      // odd bars from his own takes, even bars from the v4 takes (held vowels, so less stretch)
      ...Array.from({ length: 96 }, (_, b) => b % 2
        ? { src: CHORALE_SYL[(b >> 1) % 4], bar: b, beat: 1, stretch: 6, targets: CHORALE_V[chord(b)], gain: choraleGain(b) }
        : { src: CHORALE_V4[(b >> 1) % CHORALE_V4.length], bar: b, beat: 1, stretch: 2.5, targets: CHORALE_V[chord(b)], gain: choraleGain(b) * 0.9 }),
      { src: "word:room", bar: 96, beat: 1, stretch: 9, targets: CHORALE_V.C, gain: 0.5 },
    ].map((e) => ({ ...e, angel: true })) : !VLEAN ? [] : [
      ...[0, 2, 4, 6].map((b, i) => ({ src: i % 2 ? "word:fly" : "word:room", bar: b, beat: 1, stretch: 6, pitch: 12, harm: [4, 7], gain: 0.5 })),
      ...[72, 74].map((b) => ({ src: "word:room", bar: b, beat: 1, stretch: 6, pitch: 12, harm: [4, 7], gain: 0.6 })),
      ...[76, 80, 84, 88, 92].map((b, i) => ({ src: i % 2 ? "word:fly" : "word:room", bar: b, beat: 1, stretch: 7, pitch: 12, harm: [4, 7], gain: 0.45 })),
      { src: "word:room", bar: 96, beat: 3, stretch: 5, pitch: 12, harm: [4, 7], gain: 0.5, angel: true },
    ].map((e) => ({ ...e, angel: true }));
    for (const ev0 of [...(DRAWN ? [] : score.events ?? []), ...ANGEL]) {
      let ev = ev0;
      if (VLEAN) {
        if (ev.bar >= BARS) continue;
        if (ev.src.startsWith("take:") && !ev.src.startsWith(`take:${LEAN_SET}:`)) continue;
        ev = { ...ev };
        if (!ev.angel) {
          // one harmony at most; none on the first vocal; a plain spoken close
          ev.harm = ev.bar < 24 || ev.bar >= 96 ? [] : (ev.harm ?? []).slice(0, 1);
          if (ev.bar >= 96) ev.stretch = Math.min(ev.stretch ?? 1, 1.3);
          if (ev.bar < 20) ev.gain = (ev.gain ?? 1) * 0.7;
        }
      }
      const stretch = ev.stretch ?? 1, pitch = ev.pitch ?? 0;
      let fromMs, toMs, srcWav = haveAiry && ev.bar < 24 && !ev.angel ? airyF : leadF;
      if (ev.src.startsWith("take:")) {         // take:<id>:<text>[#n]
        const m = /^take:([^:]+):(.+)$/.exec(ev.src);
        if (!m || !ensureTakeWords(m[1])) continue;
        const [word, nth] = m[2].split("#");
        const hits = takeWords[m[1]].filter(
          (x) => x.text.toLowerCase() === word.toLowerCase());
        const w = hits[Number(nth ?? 0)];
        if (!w) continue;
        fromMs = w.fromMs; toMs = w.toMs;
        srcWav = `${OUT}/imab-set-${m[1]}.wav`;
      } else if (ev.src.startsWith("v4:")) {             // v4:<take>#n — an ElevenLabs v4 take (bin/takes.mjs)
        const [slug, nth] = ev.src.slice(3).split("#");
        const base = `${REPO}/aesthetic-computer-vault/voice/jeffrey-phonemes/phrases/${slug}`;
        if (!existsSync(`${base}.json`)) continue;
        const syl = JSON.parse(readFileSync(`${base}.json`, "utf8")).syllables[Number(nth ?? 0)];
        if (!syl) continue;
        srcWav = `${WORK}/v4-${slug}.wav`;
        if (!existsSync(srcWav)) sh("ffmpeg", ["-hide_banner", "-loglevel", "error", "-y", "-i", `${base}.mp3`, "-ar", String(SR), "-ac", "1", srcWav]);
        fromMs = Math.round(syl[0] * 1000); toMs = Math.round(syl[1] * 1000);
      } else if (ev.src.startsWith("words:")) {          // span: words:just..tume
        const [a2, b2] = ev.src.slice(6).split("..");
        const s1 = findSyl(a2), s2 = findSyl(b2);
        if (!s1 || !s2) continue;
        fromMs = s1.fromMs; toMs = s2.toMs;
      } else if (ev.src.startsWith("word:")) {
        const w = findSyl(ev.src.slice(5));
        if (!w) continue;
        fromMs = w.fromMs; toMs = w.toMs;
      } else continue;
      const t = T(ev.bar) + ((ev.beat ?? 1) - 1) * BEAT;
      const barChord = chord(Math.min(ev.bar, BARS - 1));
      // a chorale event names its notes outright (targets: MIDI, bass first);
      // anything else is offsets snapped to the bar's chord
      const layers = ev.targets ? ev.targets.map((m, i) => [m, i === 0 ? 0.8 : 0.6, true])
        : [[pitch, 1], ...(ev.harm ?? []).filter((h) => h !== 0).map((h) => [pitch + h, 0.55])];
      for (const [pp, hg, exact] of layers) {
        let y;
        if (pp === 0 && !exact) {
          y = wordWav(fromMs, toMs, stretch, 0, srcWav);   // as sung, untouched
        } else {
          const srcMidi = measure(["src", srcWav, String(fromMs), String(toMs)]);
          if (srcMidi === null) {
            y = wordWav(fromMs, toMs, stretch, pp, srcWav); // unpitched word — raw shift
            gate.missed++;
          } else {
            const target = exact ? pp : snapToChord(srcMidi + pp, barChord);
            let shift = target - srcMidi;
            y = wordWav(fromMs, toMs, stretch, Number(shift.toFixed(2)), srcWav);
            const cut = `${WORK}/hb-w-${wordKey(fromMs, toMs, stretch, Number(shift.toFixed(2)), srcWav)}.wav`;
            const got = y ? measure(["wav", cut]) : null;
            if (got !== null && Math.abs(got - target) > 0.3) {
              shift += target - got;                        // one correction pass
              y = wordWav(fromMs, toMs, stretch, Number(shift.toFixed(2)), srcWav) ?? y;
              gate.corrected++;
            } else if (got !== null) gate.ok++;
            else gate.missed++;
          }
        }
        if (!y) continue;
        // a chorale chord swells in and lets go, overlapping the next
        if (ev.targets) putf(choirStem, y, t - 0.12, (ev.gain ?? 1) * hg, Math.floor(0.35 * SR), y.length, Math.floor(0.6 * SR));
        else put(stretch >= 2.5 ? choirStem : voxStem, y, t, (ev.gain ?? 1) * hg);
        placed++;
      }
    }
    console.log(`word score: ${placed} placements · pitch gate ` +
      `${gate.ok} on target, ${gate.corrected} corrected, ${gate.missed} unmeasurable`);
  }

  // halo: the lead through the church send, wide and behind
  sh(PY, [`${REPO}/spinging/lib/vocal_bus.py`, "reverb", DRAWN ? plainF : leadF,
    `${WORK}/hb-halo.wav`, PLAIN ? "-17" : BACH ? "-13" : VLEAN ? "-11" : "-14", PLAIN ? "1.8" : BACH ? "2.8" : VLEAN ? "2.6" : "1.6"]);
  if (existsSync(`${WORK}/hb-halo.wav`)) {
    const halo = readF32(`${WORK}/hb-halo.wav`);
    // VLEAN: 60 ms pre-delay so the words stay in front of their own church
    for (const door of LEAD_DOORS) put(haloStem, halo, T(door) + (VLEAN ? 0.06 : 0), PLAIN ? 0.8 : VLEAN ? 1.4 : 1);
  }
  if (VLEAN && !PLAIN) {   // shimmer: his own take an octave up, formants kept, only as reverb
    const up = `${WORK}/hb-shim-up.wav`, upf = `${WORK}/hb-shim-f.wav`, shim = `${WORK}/hb-shim.wav`;
    sh("rubberband", ["-p", "12", "-F", "-q", leadF, up]);
    sh("ffmpeg", ["-hide_banner", "-loglevel", "error", "-y", "-i", up, "-af", "highpass=f=700,volume=0.6", "-ar", String(SR), "-ac", "1", upf]);
    sh(PY, [`${REPO}/spinging/lib/vocal_bus.py`, "reverb", upf, shim, "-6", "3.0"]);
    if (existsSync(shim)) { const y = readF32(shim); for (const door of LEAD_DOORS) put(haloStem, y, T(door) + 0.06, 0.45); }
  }

  // BUTTERFLY CHOIR: takes stretched LONG (rubberband, formants kept)
  // at unison / +4 / +7 — ×2, ×3 and ×4 stretches so the syllables
  // dissolve into sustained tone. Runs from the second chorus onward:
  // tissue first, bloom at the break, bed under the finale
  const choirSrc = VLEAN ? [VOXF] : [VOXF, ...sets.map((f) => `${OUT}/${f}`)].slice(0, 3);
  const variants = [];
  choirSrc.forEach((src, i) => {
    const recipe = VLEAN ? [[2.0, 0], [3.0, 0]] : i === 0
      ? [[2.0, 0], [2.0, 4], [2.0, 7], [3.0, 0], [3.0, 7], [4.0, 0]]
      : [[2.0, 0], [3.0, 0]];
    for (const [stretch, pitch] of recipe) {
      const out = `${WORK}/hb-choir-${i}-${stretch}-${pitch}${BACH ? "-r3" : ""}.wav`;
      if (!existsSync(out))
        sh("rubberband", [...(BACH ? ["-3"] : []), "-t", String(stretch), "-p", String(pitch), "-F",
          "-q", src, out]);
      if (existsSync(out)) variants.push({ out, stretch });
    }
  });
  const CHOIR_AT = VLEAN ? [[72, 0.8], [76, 0.4]]
    : [[56, 0.3], [64, 0.4], [72, 0.9], [76, 0.7], [84, 0.55]];
  for (const [vi, v] of variants.entries()) {
    const y = readF32(v.out);
    for (const [at, w] of CHOIR_AT) {
      if (v.stretch >= 3 && at < 72) continue;  // deepest drones save for the bloom
      if (PLAIN && v.stretch < 3 && at === 72) continue;  // no worded strand in the break
      putf(choirStem, y, T(at), w * (0.4 - vi * 0.03), Math.floor(2.5 * SR), y.length, 0);
    }
  }

  // HOLYVOX: the angelic cut — note-locked half-time with its church
  // halo already printed. Sustained tissue through verse 2, the break
  // bloom, and the whole finale
  const HOLY = `${OUT}/imab-holyvox.wav`;
  if (existsSync(HOLY)) {
    const holy = readF32(HOLY);
    // VLEAN: holyvox is the colour — the way in (first 8 bars only, then it
    // hands over to the first vocal), verse 2, the break, and the finale
    for (const [at, w, bars] of (PLAIN ? [[32, 0.4], [76, 0.6]] : VLEAN ? [[0, 0.8, 8], [40, 0.55], [72, 1.0], [76, 0.6], [88, 0.6, 9]]
      : BACH ? [[0, 0.6, 8], [72, 0.9, 4]]
      : [[40, 0.5], [72, 1.0], [76, 0.7], [88, 0.7]])) {
      const lim = bars ? Math.floor(bars * BAR * SR) : holy.length;
      putf(choirStem, holy, T(at), w * 0.5, Math.floor(2 * SR), lim, Math.floor(2 * SR));
    }
  }
  // the angels sway — slow amplitude wobble across the whole choir
  wob(choirStem, { sampleRate: SR, target: "amp", rate: 0.09, depth: 0.22 });
  console.log(`vox: lead + ${sets.length} group takes + ${variants.length} choir strands + holyvox`);
} else if (!BACH) console.log("· no vocal found — baking the instrumental bed");

// ── --bach: THE CHOIR SINGS THE LINE (@jeffrey 2026-12-01: "sing on one
// rhythm … not these shorter echoes, rather more choral backups of the
// same timing", "borrow from the tombomb engineering"). The whole line said
// by his v4 voice (bin/takes.mjs) is sung by tombomb's singer
// (pop/tombomb/bin/sing.py: WORLD resynthesis, each syllable slid onto its
// note, part of the take's own pitch movement kept, a vibrato that grows as
// a note is held) onto the notepat melody where he sang it, in the subject's
// rhythm at half time — eight bars a statement. Three backups sing the same
// syllables at the same moments, each from a different take: a chord tone
// over him, a chord tone under, and the chord's root low ─────
if (STORY) {
  let source, timing;
  if (LOOP) {
    // This take includes the quiet "it's" pickup. Stretch the continuous performance
    // once, so every return keeps its consonants, melody, breaths and final word.
    let performance = resolve(OUT, "imab-set-7427025009693986079.wav");
    source = resolve(WORK, "full-performance.wav");
    const duration = 8 * BAR - (CLASSIC_TONE ? 0.005 : 0.45) + LEAD_IN;
    const stretchArgs = ["-q", "-3", "-D", duration.toFixed(6)];
    if (CLASSIC_TONE) {
      const result = sh(PY, [resolve(HERE, "oldvox_timing.py"), performance,
        resolve(OUT, "imab-set-7427025009693986079-targets.fitted.json"),
        resolve(OUT, "imab-sacredvox.lyrics.json"), WORK, String(duration), ...(PAIRED ? ["--paired"] : []),
        ...(WORD_COMP ? ["--word-comp"] : []), ...(LEAD_IN ? ["--lead-in", String(LEAD_IN)] : [])]);
      if (result.status !== 0) throw new Error("could not restore Oldvox lead timing");
      performance = resolve(WORK, "take-with-rests.wav");
      stretchArgs.push("-M", resolve(WORK, "phrase-timing.map"));
    } else if (FLOW) {
      // Source seconds are landmarks on this note-set WAV. Target seconds leave
      // "a" as a pickup, hold the octave on "-ping", and breathe at phrase ends.
      const anchors = TONE ? [
        [0.19, 0.37], [0.55, 0.82], [0.72, 1.00], [1.42, 1.87],
        [2.392, 3.39], [2.652, 3.91], [3.282, 4.73], [3.965, 6.19],
        [4.96, 7.37], [5.15, 7.79], [5.249, 7.91], [5.78, 8.57],
        [6.305, 9.22], [6.50, 9.48], [7.50, 10.78], [7.738, 11.27], [10.169, 14.58],
      ] : [
        [0.19, 0.16], [0.55, 0.70], [0.72, 0.84], [1.42, 1.20],
        [2.392, 2.99], [2.652, 3.60], [3.282, 4.44], [3.965, 5.90],
        [4.96, 7.00], [5.15, 7.56], [5.249, 7.69], [6.305, 8.72],
        [6.50, 9.08], [7.50, 10.49], [7.738, 11.12], [10.169, 14.48],
      ];
      const mapFile = resolve(WORK, "phrase-timing.map");
      const frames = anchors.map(pair => pair.map(sec => Math.round(sec * SR)).join(" "));
      writeFileSync(mapFile, frames.join("\n") + "\n");
      stretchArgs.push("-M", mapFile);
    }
    const stretch = sh("rubberband", [...stretchArgs, performance, source]);
    if (stretch.status !== 0) throw new Error("could not fit the complete performance to eight bars");
    if (LANG) {
      // his lead in the language: each phrase said by jeffrey-pvc, cut at its syllables and
      // sung by aesthetivox (cult/bin/sing.py) on the tune's notes, on the English take's clock
      const L = JSON.parse(readFileSync(resolve(HERE, `../i18n/${LANG}.json`), "utf8"));
      const said = spawnSync("node", [resolve(HERE, "i18n.mjs"), LANG], { encoding: "utf8" });
      if (said.status !== 0) throw new Error(`i18n.mjs failed: ${said.stderr}`);
      const lead = JSON.parse(said.stdout).lead;
      const tune = JSON.parse(readFileSync(resolve(WORK, "melody.json"), "utf8"));
      const NM = { C: 0, D: 2, E: 4, F: 5, G: 7, A: 9, B: 11 }, mid = (n) => 12 * (+n.slice(-1) + 1) + NM[n[0]] + (n[1] === "#" ? 1 : 0);
      const total = readF32(source).length / SR;
      let k = 0;
      const phrases = L.lead.map((p, j) => {
        const wav = `${WORK}/lingua-${LANG}-${j}.wav`;
        sh("ffmpeg", ["-y", "-v", "error", "-i", lead[j], "-ac", "1", "-ar", String(SR), "-c:a", "pcm_f32le", wav]);
        const notes = [];
        for (let q = 0; q < p.syllables; q++, k++) {
          const [t, n] = tune[k], next = tune[k + 1]?.[0] ?? Math.min(total - 0.3, t + 1.4);
          notes.push([t, Math.max(0.12, next - t - 0.02), mid(n)]);
        }
        return { wav, syllables: p.syllables, notes };
      });
      if (k !== tune.length) throw new Error(`i18n/${LANG}.json: ${k} syllables for the tune's ${tune.length} notes`);
      writeFileSync(`${WORK}/lingua-${LANG}.json`, JSON.stringify({ sr: SR, length: total, phrases }));
      source = resolve(WORK, `full-performance-${LANG}.wav`);
      if (sh(PY, [resolve(HERE, "lingua.py"), `${WORK}/lingua-${LANG}.json`, source]).status !== 0) throw new Error("lingua.py failed");
      console.log(`lingua: his lead sung in ${LANG} (${k} syllables)`);
    }
  } else {
    timing = JSON.parse(readFileSync(`${OUT}/imab-sacredvox.lyrics.json`, "utf8"));
    source = resolve(HERE, "..", timing.stem);
  }
  const choirFile = `${WORK}/unison.wav`;
  const choirArgs = [resolve(HERE, "unison.py"), source, choirFile];
  if (TONE) {
    choirArgs.push(resolve(WORK, "carrier.wav"), String(8 * BAR), String(LOOP_PASSES.length), String(2 * BAR + TAIL), String(vocalPickup));
    if (CLEAN) choirArgs.push("--soft-overtones");
    if (CLASSIC_TONE) choirArgs.push("--follow-melody", resolve(WORK, "melody.json"));
    if (CLOSURE_GATE) choirArgs.push("--closure-gate");
    if (CLOSURE_AIR) choirArgs.push("--consonant-air");
    // the hum follows the passes through the record's gaps instead of running on
    // …and the carrier is mixed AFTER the release edit, so its passes start where they
    // land in the edit, not where they were composed (the new intro bars and the cuts
    // had left the melody lead playing against the wrong bars: "the synth needs to be
    // moved too … the melody lead")
    if (REVEAL) {
      const edited = (bar) => { let o = 0; for (const [a, z] of RELEASE_BARS) { if (bar >= a && bar < z) return o + bar - a; o += z - a; } return null; };
      choirArgs.push("--starts", LOOP_PASSES.map(([bar]) => edited(bar)).filter((b) => b != null).map((b) => (b * BAR).toFixed(6)).join(","));
    }
  }
  // --reveal: the choir grows — pass n of the butterfly loop carries n−1 harmony voices
  const HARMS = REVEAL ? LOOP_PASSES.length - 1 : 0;
  if (HARMS) choirArgs.push("--harmonies", String(HARMS));
  const result = sh(PY, choirArgs);
  if (result.status !== 0) throw new Error("could not render the Whistlegraph unison");
  const choir = readF32(choirFile);
  if (LOOP) {
    if (choir.length > Math.floor((8 * BAR - vocalPickup) * SR)) throw new Error("vocal exceeds its eight-bar pass");
    const harms = Array.from({ length: HARMS }, (_, k) => readF32(`${WORK}/unison-harm${k + 1}.wav`));
    harmBufs = harms.map((_, k) => BUS(`harm${k + 1}`));
    if (REVEAL) {
      // "butter, butter, buutter, buttttter" (@jeffrey 2026-12-04, "like we had way before";
      // then "smoother, arpeggiated … stretch aesthetivooooox"): one a bar for the four
      // bars before passes 24 / 56 / 76, each climbing to the next chord tone and held
      // longer, sung through the aesthetivox WORLD chain (pop/cult/bin/sing.py: vowels
      // sustain, consonants stay short, vibrato blooms). The last one is sung by as many
      // choir voices as stand at that door, on the chord tones under it, in their seats
      const SING = resolve(HERE, "../../cult/bin/sing.py");
      const word = `${WORK}/butter-word.wav`;
      if (sh("ffmpeg", ["-y", "-v", "error", "-i", source, "-ss", (1.93 + LEAD_IN).toFixed(3), "-to", (2.67 + LEAD_IN).toFixed(3), "-c:a", "pcm_f32le", word]).status !== 0)
        throw new Error("could not cut the butter word");
      const PCS = { C: [0, 4, 7], F: [5, 9, 0], G: [7, 11, 2], Am: [9, 0, 4], Dm: [2, 5, 9] };
      const NAMES = ["C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B"];
      const nm = (m) => `${NAMES[m % 12]}${Math.floor(m / 12) - 1}`;
      const toneUp = (m, ch) => { while (!PCS[ch].includes(m % 12)) m++; return m; };
      const toneDown = (m, ch) => { while (!PCS[ch].includes(m % 12)) m--; return m; };
      const sung = (m, beats, tag) => {
        const out = `${WORK}/butter-${tag}-${nm(m)}-${beats}${LX}.wav`;
        if (!existsSync(out)) {
          const r = sh(PY, [SING, word, out, "--notes", `${nm(m)}:${(beats * BEAT).toFixed(3)}`, "--f0-floor", "80",
            "--vibrato-cents", "26", "--vibrato-onset-ms", "280", "--formant-db", "2.4", "--release-ms", "240", "--attack-ms", "18"]);
          if (r.status !== 0) throw new Error(`aesthetivox could not sing butter on ${nm(m)}`);
        }
        return readF32(out);
      };
      const BEATS = [1, 1.5, 2.5, 3.75];
      // DIPPED BY THE BEATS (@jeffrey 2026-12-04: "the butter butter parts could be dipped by
      // the beats"): every butter pumps — on each eighth note it drops away and swells back
      // over 90 ms, as if the kick were sitting on it
      const pump = (y, at) => {
        const out = new Float32Array(y.length), e8 = BEAT / 2;
        for (let j = 0; j < y.length; j++) { const ph = ((at + j / SR) % e8 + e8) % e8; out[j] = y[j] * (1 - 0.65 * Math.exp(-ph / 0.09)); }
        return out;
      };
      if (REVEAL) {
        // THE SECOND ROUND: "butter, butter, butterflyyyyyyyy" (@jeffrey 2026-12-04: "can it
        // be butter butter butterflyyyy, and we hold the flyyyy, and push it around into
        // infinity like with epic flange flap wavering"). The whole word sung from bar 74,
        // "but-ter" quick and climbing, the "fly" held ten beats over the stop and into the
        // finale, the choir under it; then the held fly goes round the room (an orbiting
        // seat), flanged (a sweeping 1-9 ms comb with feedback), wavering (a tremolo that
        // speeds up), into a long hall that rings on under the finale
        const wordFly = `${WORK}/butterfly-word.wav`;
        sh("ffmpeg", ["-y", "-v", "error", "-i", source, "-ss", (1.93 + LEAD_IN).toFixed(3), "-to", (3.45 + LEAD_IN).toFixed(3), "-c:a", "pcm_f32le", wordFly]);
        const ch74 = chord(74), m0 = toneUp(54, ch74), mFly = toneUp(m0 + 4, chord(76));
        const singFly = (a, b, f, tag) => {
          const out = `${WORK}/butterfly-${tag}-${nm(a)}-${nm(f)}${LX}.wav`;
          if (!existsSync(out)) {
            const spec = `${nm(a)}:${(0.5 * BEAT).toFixed(3)},${nm(b)}:${(0.5 * BEAT).toFixed(3)},${nm(f)}:${(9 * BEAT).toFixed(3)}`;
            const r = sh(PY, [SING, wordFly, out, "--notes", spec, "--f0-floor", "80", "--vibrato-cents", "30", "--vibrato-onset-ms", "400", "--formant-db", "2.4", "--release-ms", "600", "--attack-ms", "18"]);
            if (r.status !== 0) throw new Error("aesthetivox could not sing butterfly");
          }
          return readF32(out);
        };
        const flyLead = singFly(m0, m0 + 2, mFly, "lead");
        // THE LAST "IN MY ROOM" (@jeffrey 2026-12-04: "repeat 'in my room' and hold
        // rooooooom in the end"): once the room choir has gone, in the bedroom he sings it
        // again — "in my" on the upbeats, then "room" held two bars on C over the last chord,
        // a third and a fifth above him, the long hall behind
        {
          const wordRoom = `${WORK}/inmyroom-word.wav`;
          sh("ffmpeg", ["-y", "-v", "error", "-i", source, "-ss", "13.50", "-to", "15.60", "-c:a", "pcm_f32le", wordRoom]);
          const singRoom = (a, b, c, tag) => {
            const out = `${WORK}/inmyroom-${tag}-${nm(a)}-${nm(c)}${LX}.wav`;
            if (!existsSync(out)) {
              const spec = `${nm(a)}:${(0.5 * BEAT).toFixed(3)},${nm(b)}:${(0.5 * BEAT).toFixed(3)},${nm(c)}:${(8 * BEAT).toFixed(3)}`;
              const r = sh(PY, [SING, wordRoom, out, "--notes", spec, "--f0-floor", "80", "--vibrato-cents", "24", "--vibrato-onset-ms", "500", "--formant-db", "2.4", "--release-ms", "900", "--attack-ms", "18"]);
              if (r.status !== 0) throw new Error("aesthetivox could not sing in my room");
            }
            return readF32(out);
          };
          // (@jeffrey: the resung ending "is weird") — so it is his own "in my room" as he sang
          // it, and the "room" is held by freezing its vowel: overlapping 120 ms grains taken
          // from the middle of the "oo", each from a slightly different spot, for two bars,
          // fading away under the last chord
          void singRoom;
          const at = T(92) + 3 * BEAT - 0.1;
          const said = readF32(wordRoom), vowel0 = Math.round(1.32 * SR), vowel1 = Math.round(1.7 * SR);
          // (@jeffrey: "the ending should be sewn up, right now it was repeating" — the grains
          // stuttered) — so the "oo" is one smooth held vowel: its middle stretched, formants
          // kept, to two bars, joined to "in my r-" with a 40 ms crossfade, dying away
          const hold = Math.round(2 * BAR * SR);
          const vw = `${WORK}/room-vowel.wav`, vl = `${WORK}/room-vowel-held.wav`;
          writeFileSync(`${WORK}/room-vowel.f32`, Buffer.from(said.slice(vowel0, vowel1).buffer));
          sh("ffmpeg", ["-y", "-v", "error", "-f", "f32le", "-ar", String(SR), "-ac", "1", "-i", `${WORK}/room-vowel.f32`, "-c:a", "pcm_f32le", vw]);
          if (sh("rubberband", ["-q", "-3", "-F", "-D", (hold / SR).toFixed(4), vw, vl]).status !== 0) throw new Error("rubberband could not hold room");
          const held = readF32(vl), xf = Math.round(0.04 * SR);
          const lead = new Float32Array(vowel0 + held.length);
          lead.set(said.subarray(0, vowel0 + xf));
          for (let j = 0; j < held.length; j++) {
            const inF = Math.min(1, j / xf), outF = Math.min(1, (held.length - j) / (0.7 * held.length)) ** 1.5;
            lead[vowel0 + j] = (j < xf ? lead[vowel0 + j] * (1 - inF) : 0) + held[j] * inF * outF;
          }
          putf(voxStem, lead, at, 0.95, Math.round(0.004 * SR), lead.length, Math.round(0.6 * SR));
          const wet = hall(lead, { room: 0.9, damp: 0.3, tail: 5 });
          putf(flyOrbBuf, wet, at + (lead.length / SR) * 0.3, 0.25, Math.round(0.3 * SR), wet.length, Math.round(2 * SR));
        }
        // THE ANGELS (@jeffrey 2026-12-05: "the glitching is cool but the 'on' was hard there …
        // maybe we need it as a more angelic higher pitch over everything there … like a longer
        // held 'puuuuut ooooon' … fun aesthetivoxing there"): his own "put on", resung by
        // aesthetivox an octave up (E4 over his E3) — "puuut" held for the tear's two beats,
        // "ooon" from beat three for two and a half more, a long hall behind. (Then: "by angels
        // i meant more my voice should pitch up, not add angels" — so it is one voice, his, in
        // the lead's own seat; the first print's G4-C5-E5 chord over it is gone.)
        if (POP && !LANG && !process.argv.includes("--no-angels")) {
          const wordPut = `${WORK}/puton-word.wav`;
          sh("ffmpeg", ["-y", "-v", "error", "-i", source, "-ss", "11.62", "-to", "12.13", "-af", "afade=t=out:st=0.47:d=0.04", "-c:a", "pcm_f32le", wordPut]);   // "put" alone
          const singPut = (m, tag) => {
            const out = `${WORK}/put-slide-${tag}-${nm(m)}.wav`;
            if (!existsSync(out)) {
              // HIGHER, AND SLIDING (@jeffrey 2026-12-05: "can it go higher and be sliding"): "puuut"
              // starts on E4 and slides up the scale to C5 across the tear; "ooon" takes it on up
              // from C5 through E5 to a held G5 — scale steps a tenth of a second apart, each
              // crossfaded 90 ms into the next, so it reads as one slide and not as notes
              const B2 = 2 * BEAT, B25 = 2.5 * BEAT;
              // (then: "weird scream at 1:29, eeeeeuuuu … could we remove that?" — that was "ooon" climbing to G5.
              // Gone: only "puuut" slides, E4 up to C5 across the tear, and his own "on" follows as he sang it)
              void B25;
              const spec = [[m, 0.3], [m + 3, 0.12], [m + 5, 0.12], [m + 7, 0.12], [m + 8, B2 - 0.66]].map(([n, d]) => `${nm(n)}:${d.toFixed(3)}`).join(",");
              const r = sh(PY, [SING, wordPut, out, "--notes", spec, "--f0-floor", "80", "--xfade-ms", "90", "--overshoot-cents", "0", "--vibrato-cents", "22", "--vibrato-onset-ms", "320", "--formant-db", "3", "--release-ms", "220", "--attack-ms", "22"]);
              if (r.status !== 0) throw new Error("aesthetivox could not sing put on");
            }
            return readF32(out);
          };
          let sum = null;
          [[64, 1.0]].forEach(([m, g], k) => {
            // levelled: his "on" is 6 dB under his "put" as sung, so each take is ridden to one
            // level (a 60 ms follower, the quiet edges left alone), then eased off over the last beat
            const y = singPut(m, `a${k}`).slice(), kf = 1 - Math.exp(-1 / (0.06 * SR));
            let e = 0, pk = 1e-9; const env = new Float32Array(y.length);
            for (let j = 0; j < y.length; j++) { e += kf * (y[j] * y[j] - e); env[j] = Math.sqrt(e); pk = Math.max(pk, env[j]); }
            for (let j = 0; j < y.length; j++) y[j] *= 0.1 / Math.max(env[Math.min(y.length - 1, j + Math.round(0.03 * SR))], 0.3 * pk) * Math.min(1, (y.length - j) / (0.2 * SR));   // "ooon" 3 dB up: the band is back under it
            putf(voxStem, y, T(82) - 0.015, 2.2 * g, Math.round(0.01 * SR), y.length, Math.round(0.5 * SR));
            sum ??= new Float32Array(y.length); for (let j = 0; j < Math.min(sum.length, y.length); j++) sum[j] += g * y[j];
          });
          const wet = hall(sum, { room: 0.9, damp: 0.3, tail: 4 });
          putf(flyOrbBuf, wet, T(82), 0.16, Math.round(0.05 * SR), wet.length, Math.round(2 * SR));
          console.log("put on: \"puuut\" slides up from E4 to C5 over the tear; \"on\" is his own");
        }
        // dry, in front: the word as he sings it
        putf(voxStem, flyLead, T(74), 0.95, Math.round(0.004 * SR), flyLead.length, Math.round(0.3 * SR));
        // the /fl/ of his own "fly" laid over the resung one, so the lips and the tongue are
        // heard (@jeffrey: "the 'fl' in 'fly' … pronounced the 'l', lippy tongue l sound")
        {
          const fl = `${WORK}/fly-fl.wav`;
          // (--lang: his English "fl" is not in the word any more, so it stays out)
          if (!LANG) sh("ffmpeg", ["-y", "-v", "error", "-i", resolve(OUT, "imab-set-7427025009693986079.wav"), "-ss", "2.115", "-to", "2.27", "-ac", "1", "-ar", String(SR), "-af", "afade=t=in:d=0.005,afade=t=out:st=0.12:d=0.035", "-c:a", "pcm_f32le", fl]);
          const y = LANG ? new Float32Array(0) : readF32(fl);
          if (y.length) putf(voxStem, y, T(74) + BEAT - 0.03, 1.6, 0, y.length, Math.round(0.03 * SR));
        }
        // the choir under the fly
        let h = mFly;
        for (let k = 0; k < 4; k++) {
          h = toneDown(h - 1, chord(76));
          const y = singFly(toneDown(m0 - 3 - 2 * k, ch74), toneDown(m0 - 1 - 2 * k, ch74), h, `h${k}`);
          putf(harmBufs[k], y, T(74) + 0.012 * (k + 1), 0.6, Math.round(0.02 * SR), y.length, Math.round(0.3 * SR));
        }
        // THE BASS UNDER THE FLY (@jeffrey 2026-12-04: "for the last held flyyyy after the
        // butters can we have deep bass vocal there too"): him again, an octave and a half
        // down — "but-ter" on the chord's roots, the "fly" held on low C (C2), a C3 above it
        // for body, in the middle under everything
        {
          const lo = (m) => { while (m > 43) m -= 12; return m; };
          const r74 = lo(BASSM[ch74] ?? 43), r76 = 36;
          const deep = singFly(r74, r74, r76, "bass2");
          const body = singFly(r74 + 12, r74 + 12, r76 + 12, "bass3");
          putf(voxStem, deep, T(74), 0.75, Math.round(0.01 * SR), deep.length, Math.round(0.4 * SR));
          putf(harmBufs[0], body, T(74) + 0.01, 0.4, Math.round(0.01 * SR), body.length, Math.round(0.4 * SR));
        }
        // into infinity: flange + waver + orbit + a long hall, from where the fly begins
        const flyAt = Math.round(BEAT * SR), n = flyLead.length - flyAt, fx = new Float32Array(n);
        const fb = new Float32Array(n);
        for (let i = 0; i < n; i++) {
          const t = i / SR, d = (1 + 4 * (1 + Math.sin(2 * Math.PI * 0.3 * t))) * 0.001 * SR;
          const j = i - d, j0 = Math.floor(j), del = j0 >= 0 ? fb[j0] + (fb[j0 + 1] - fb[j0]) * (j - j0) : 0;
          fb[i] = flyLead[flyAt + i] + 0.6 * del;
          const waver = 1 - 0.35 * (0.5 + 0.5 * Math.sin(2 * Math.PI * (3 + 4 * t / (n / SR)) * t));
          fx[i] = (flyLead[flyAt + i] + 0.8 * del) * waver * Math.min(1, t / 0.4);
        }
        const tail = hall(fx, { room: 0.94, damp: 0.25, tail: 7 });
        const rmsF = (y) => { let a = 0, c = 0; for (let i = 0; i < y.length; i += 5) if (Math.abs(y[i]) > 1e-4) { a += y[i] * y[i]; c++; } return Math.sqrt(a / Math.max(1, c)); };
        const tk = 0.6 * rmsF(fx) / Math.max(1e-9, rmsF(tail)), inf = new Float32Array(tail.length);
        for (let i = 0; i < inf.length; i++) inf[i] = 0.7 * (fx[i] ?? 0) + tk * tail[i];
        putf(flyOrbBuf, inf, T(74) + BEAT, 0.9, 0, inf.length, Math.round(2.5 * SR));
      }
      for (const door of (REVEAL ? [56, 76] : [24, 56, 76])) {   // reveal: bars 20-23 belong to the wake-up
        const pass = LOOP_PASSES.findIndex(([bar]) => bar === door);
        let m = 45;
        BEATS.forEach((beats, i) => {
          if (REVEAL && door === 76 && i >= 2) return;     // the second round becomes "butterflyyyy" (below)
          const bar = door - 4 + i, ch = chord(bar), at = T(bar);
          m = toneUp(i ? m + 3 : 48, ch);
          const lead = sung(m, beats, "lead");
          if (REVEAL && door === 24) {
            // CHOPPED AND SCREWED (@jeffrey 2026-12-04: "the butter before the second drop … make
            // that cooler like a chop and screw thing, more elaborate, and start them low
            // pitched"): each butter played slowed down like a dragged record — the first a
            // fifth under and long, then rising, the last at pitch — with its "bu-" chopped
            // and stuttered in sixteenths ahead of it (three times, then two, then one), and
            // the last one's tail thrown backwards into the door
            const screw = 2 ** ((-7 + (7 * i) / 3) / 12);
            const vari = (x, r) => { const n = Math.floor(x.length / r), y = new Float32Array(n); for (let j = 0; j < n; j++) { const q = j * r, k = Math.floor(q), f = q - k; y[j] = (x[k] ?? 0) * (1 - f) + (x[k + 1] ?? 0) * f; } return y; };
            const slow = vari(lead, screw), bu = slow.slice(0, Math.round(0.11 * SR / screw));
            for (let j = 0; j < bu.length; j++) bu[j] *= Math.min(1, (bu.length - j) / (0.015 * SR));
            const chops = 3 - i;
            for (let c = 0; c < chops; c++) putf(voxStem, pump(bu, at + (c * BEAT) / 4), at + (c * BEAT) / 4, 0.7 + 0.1 * c, Math.round(0.002 * SR), bu.length, Math.round(0.01 * SR));
            const wordAt = at + (chops * BEAT) / 4, room = (4 - chops) * BEAT / 4 + (beats - 1) * BEAT;
            const take = pump(slow.subarray(0, Math.min(slow.length, Math.round((room + 0.4) * SR))), at + (chops * BEAT) / 4);
            putf(voxStem, take, wordAt, 0.9 + 0.05 * i, Math.round(0.004 * SR), take.length, Math.round(0.12 * SR));
            if (i === BEATS.length - 1) {
              const back = Float32Array.from(take.subarray(Math.max(0, take.length - Math.round(0.5 * SR)))).reverse();
              for (let j = 0; j < back.length; j++) back[j] *= (j / back.length) ** 2;
              putf(voxStem, back, T(24) - back.length / SR, 0.6, 0, back.length, Math.round(0.01 * SR));
            }
            if (i === BEATS.length - 1) {
              let h = m;
              for (let k = 0; k < Math.min(pass, HARMS); k++) {
                h = toneDown(h - 1, ch);
                const y = pump(vari(sung(h, beats, `h${k}`), screw), wordAt);
                putf(harmBufs[k], y, wordAt + 0.012 * (k + 1), 0.6, Math.round(0.02 * SR), y.length, Math.round(0.08 * SR));
              }
            }
            return;
          }
          // THE DRAG (@jeffrey 2026-12-05: "the 1:10 bu bu should pitch down, like the machine is
          // being tweaked by prutti again"): the two butters of the break sag as they sound — a
          // tape slowed by hand, the first down a minor sixth by its end, the second an octave
          if (POP && door === 76 && !process.argv.includes("--no-drag")) {
            // TWO DIFFERENT HANDS (@jeffrey 2026-12-06: "more elaborate, not just the same one
            // twice", then of a first cut with notches, dropouts and a platter stop: "toooo
            // crazy … id rather it sound a bit like me more, higher pitched"). So they stay his
            // voice and they lean up, not down: the first lifts to the chord tone above and
            // settles back onto its note; the second starts on its note and rides up to the
            // chord tone above (a fifth at most) and stays there. --plain-drag is the old pair
            // (both sagging, a minor sixth and an octave).
            const L = lead.length, y = [], PLAIN = process.argv.includes("--plain-drag");
            const up1 = Math.min(7, toneUp(m + 1, ch) - m);
            const semis = (x) => PLAIN ? -(i ? 12 : 8) * Math.min(1, x) ** 1.3
              : !i ? up1 * Math.sin(Math.PI * Math.min(1, x / 0.9)) ** 2
              : up1 * Math.min(1, x / 0.7) ** 1.3;
            for (let q = 0, j = 0; q < L - 1 && j < 1.7 * L; j++) {
              const i0 = Math.floor(q), f = q - i0;
              y.push(lead[i0] * (1 - f) + lead[i0 + 1] * f); q += 2 ** (semis(j / L) / 12);
            }
            const dl = Float32Array.from(y);
            putf(voxStem, pump(dl, at), at, 0.85 + 0.05 * i, Math.round(0.004 * SR), dl.length, Math.round(0.1 * SR));
          } else
          putf(voxStem, REVEAL ? pump(lead, at) : lead, at, 0.85 + 0.05 * i, Math.round(0.004 * SR), lead.length, Math.round(0.06 * SR));
          if (i === BEATS.length - 1) {
            let h = m;
            for (let k = 0; k < Math.min(pass, HARMS); k++) {
              h = toneDown(h - 1, ch);
              const y = REVEAL ? pump(sung(h, beats, `h${k}`), at) : sung(h, beats, `h${k}`);
              putf(harmBufs[k], y, at + 0.012 * (k + 1), 0.7, Math.round(0.02 * SR), y.length, Math.round(0.08 * SR));
            }
          }
        });
      }
    }
    // the screams are OFF (@jeffrey 2026-12-04: they didn't harmonize or match his syllables
    // — "i dont like the screaming, lets ditch it"); --screams brings the experiment back
    if (REVEAL && process.argv.includes("--screams")) {
      // THE SCREAMS (bin/screams.mjs: the hook screamed by jeffrey-pvc, frothyscreama's
      // recipe). Chorus 2 (bar 56) gets the plain takes as a shadow either side of him,
      // held one note a bar in his chest; the finale (bar 76) gets the chaos delivery,
      // aesthetivoxed (pop/frothyscreama/bin/aesthetivox-scream.py, wild mode) into hard
      // sixteenth arpeggios over the chord — the modem warble — stacked the frothyscreama
      // way: the take in the middle, the same take a few cents off in each ear, an octave
      // under. Then the bedroom (bar 84) takes it all away.
      const list = spawnSync("node", [resolve(HERE, "screams.mjs")], { encoding: "utf8" });
      if (list.status !== 0) throw new Error(`screams.mjs failed: ${list.stderr}`);
      const takes = JSON.parse(list.stdout);
      const LINE_AT = [0.0, 3.871, 7.705, 11.613, 13.548];          // where each line starts in a pass
      const LINE_DUR = [3.6, 3.6, 3.7, 1.85, 2.3];
      const PC = { C: 0, F: 5, G: 7, Am: 9, Dm: 2 }, MINOR = new Set(["Am", "Dm"]);
      const regRoot = (ch) => { let r = 60 + PC[ch]; if (r > 69) r -= 12; return r; };
      const arp = (ch) => { const r = regRoot(ch), th = MINOR.has(ch) ? 3 : 4; return [r - 12, r - 5, r - 12 + th, r, r + 7, r + th, r + 12, r - 5]; };
      const held = (ch) => [regRoot(ch) - 12];
      const AV = resolve(HERE, "../../frothyscreama/bin/aesthetivox-scream.py"), jobs = [], placed = [];
      for (const [door, kind] of [[56, "plain"], [76, "wild"]]) takes.forEach((tk, i) => {
        const wav = `${WORK}/scream-${tk.id}-${kind}.wav`;
        if (!existsSync(wav)) sh("ffmpeg", ["-y", "-v", "error", "-i", tk[kind], "-af", "silenceremove=start_periods=1:start_threshold=-45dB,areverse,silenceremove=start_periods=1:start_threshold=-45dB,areverse", "-ac", "1", "-ar", String(SR), wav]);
        const t0 = T(door) + vocalPickup + LINE_AT[i], segs = [];
        for (let b = Math.floor(t0 / BAR); T(b) < t0 + LINE_DUR[i]; b++) segs.push([Math.max(0, T(b) - t0), (kind === "wild" ? arp : held)(chord(b))]);
        for (const transpose of kind === "wild" ? [0, -12] : [0]) {
          const key = createHash("sha1").update(JSON.stringify([tk[kind], segs, LINE_DUR[i], transpose, kind, BEAT])).digest("hex").slice(0, 10);
          const out = `${WORK}/scream-${tk.id}-${kind}-${key}.f32`;
          jobs.push({ in: wav, out, dur: LINE_DUR[i], step: BEAT / 4, transpose, segs, ...(kind === "wild" ? { mode: "wild", nat: 0.4 } : {}) });
          placed.push({ out, t0, kind, transpose });
        }
      });
      writeFileSync(`${WORK}/scream-jobs.json`, JSON.stringify({ sr: SR, jobs }));
      if (sh(PY, [AV, `${WORK}/scream-jobs.json`]).status !== 0) throw new Error("aesthetivox-scream failed");
      const rmsOf = (y) => { let a = 0, n = 0; for (const v of y) if (Math.abs(v) > 1e-3) { a += v * v; n++; } return Math.sqrt(a / Math.max(1, n)); };
      const leadRms = rmsOf(choir);
      const detune = (y, cents) => { const r = 2 ** (cents / 1200), z = new Float32Array(Math.floor(y.length / r)); for (let i = 0; i < z.length; i++) { const p = i * r, j = Math.floor(p), f = p - j; z[i] = (y[j] ?? 0) * (1 - f) + (y[j + 1] ?? 0) * f; } return z; };
      let n = 0;
      for (const { out, t0, kind, transpose } of placed) {
        if (!existsSync(out)) continue;
        const b = readFileSync(out), raw = new Float32Array(b.buffer.slice(b.byteOffset, b.byteOffset + (b.length & ~3)));
        const scale = leadRms / Math.max(1e-9, rmsOf(raw)), y = raw.map((v) => v * scale);
        const fade = [Math.round(0.01 * SR), Math.round(0.08 * SR)];
        if (transpose) { putf(scrO, y, t0, 0.4, fade[0], y.length, fade[1]); n++; continue; }
        const g = kind === "wild" ? 1 : 0.32;
        if (kind === "wild") putf(scrC, y, t0, 0.85, fade[0], y.length, fade[1]);
        putf(scrL, detune(y, -9), t0 + 0.011, g * 0.6, fade[0], y.length, fade[1]);
        putf(scrR, detune(y, 8), t0 + 0.017, g * 0.6, fade[0], y.length, fade[1]);
        n++;
      }
      console.log(`screams: ${n} of ${placed.length} placed (chorus 2 shadow · finale warble)`);
    }
    if (REVEAL) {

      // THE CALL (bin/adlibs.mjs + bin/phonecall.py): between his first and second pass,
      // friends on a Skype line, sung (@jeffrey: "i miss the phone call pitching … two
      // different … a girl and boy … and we vox them"). Laura, left, over Am: "is he gonna do
      // it again?" climbing to a question against the hammered chord. Over G the answer —
      // Jessica on the right with Will, a boy, a tenth under her: "yes! i think so!". Each
      // line through the aesthetivox chain (pop/cult/bin/sing.py), then the light VoIP line
      const ad = spawnSync("node", [resolve(HERE, "adlibs.mjs")], { encoding: "utf8" });
      if (ad.status !== 0) throw new Error(`adlibs.mjs failed: ${ad.stderr}`);
      const AD = JSON.parse(ad.stdout), E8 = BEAT;
      // FIA IS THE LITTLE GIRL (@jeffrey 2026-12-06: "can [her] voice sound a bit less default
      // eleven labs … or read me the lines and ill have fia say them … cut it up and
      // aesthetivox her"). Fia read the script (Desktop: "is it going to start again.m4a",
      // "kat vox.m4a"); each take is trimmed, high-passed, lightly denoised and levelled into
      // ~/.cache/ac/imab/fia/ (Whisper checked every clip whole), and replaces the ElevenLabs
      // girl wherever it exists. The chain after is the same: up 4.2 semitones into a child,
      // her syllables snapped and placed by syllablevox, then the call line. She read "and
      // around" three ways; --fia-around 1|2|3 picks (3, the big one, by default). --no-fia
      // gives the ElevenLabs girl back. Her recordings stay out of the repo.
      if (!process.argv.includes("--no-fia")) {
        const FIA = resolve(process.env.HOME, ".cache/ac/imab/fia"), pick = process.argv.includes("--fia-around") ? process.argv[process.argv.indexOf("--fia-around") + 1] : "3";
        let n = 0;
        for (const [id, f] of [["askF", "askF"], ["yaaa", "yaaa"], ["aroundK", `around${pick}`], ["squeal", "squeal"], ["works", "works"], ["yaK", "yaK"]]) {
          const path = resolve(FIA, `${f}.wav`);
          if (existsSync(path)) { AD[id] = path; n++; }
        }
        if (n) console.log(`fia: ${n} of the little girl's lines are Fia's own (around take ${pick})`);
      }
      // talky, not sung (@jeffrey 2026-12-04: "less singy more talky"): the takes as spoken,
      // slowed to 0.88 so they don't rush; the sung version is --sung-call
      const TALKY = !process.argv.includes("--sung-call");   // a beat a syllable: "not spoken so fast"
      const SINGER = resolve(HERE, "../../cult/bin/sing.py"), CALL = resolve(HERE, "phonecall.py");
      // (@jeffrey 2026-12-04, after hearing it: "i like it better before the intro conversation"):
      // the intro talk is off; --intro-talk brings it back. The machine still boots in the intro
      const INTRO_TALK = process.argv.includes("--intro-talk");
      // WRITTEN FLOWS (@jeffrey 2026-12-06: "did we nicely percussion time the syllables of
      // these adlibs … so they work musically as well as they did before … maybe they can even
      // be better now"). On the grid was not yet musical: the stressed syllables fell where the
      // flow put them, the notes were random jumps, and Prutti and Fia sang "and around and
      // around we go" at once in two rhythms. So her question, her cheer and "and around" are
      // written out: each syllable on a 16th chosen for it (the stressed ones on beats, "is it"
      // and "and a" as pickups, "yaaa" on the snare), each note the chord tone nearest a line
      // drawn for it; and Prutti sings "and around" WITH her, the same syllables on the same
      // 16ths, under her. Each cut belongs to one take (her clips in fia/, his line as voiced);
      // a take that does not cut to it is placed as before. --no-flow places them all as before.
      const S16f = BEAT / 4, CHT = { C: [0, 4, 7], F: [5, 9, 0], G: [7, 11, 2], Am: [9, 0, 4], Dm: [2, 5, 9] };
      const nearTone = (m, t) => { const pcs = CHT[chord(Math.floor(t / BAR + 1e-6))] ?? CHT.C; for (let d = 0; d < 12; d++) for (const x of [m - d, m + d]) if (pcs.includes(((x % 12) + 12) % 12)) return x; return m; };
      // a melody as steps through the chord (0: its first tone at or above base, 1 the next …),
      // so every syllable moves (nearest tones to a drawn line collapsed into repeats)
      const chordStep = (base, k, t) => { const pcs = CHT[chord(Math.floor(t / BAR + 1e-6))] ?? CHT.C, is = (x) => pcs.includes(((x % 12) + 12) % 12);
        let x = base; while (!is(x)) x++;
        for (let n = 0; n < Math.abs(k); n++) { x += Math.sign(k); while (!is(x)) x += Math.sign(k); }
        return x; };
      const NN = ["C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B"];
      // …but a syllable pulled far from where it was sung loses its consonants (written notes
      // turned her "we go" into "me too"), so by default each syllable goes to the chord tone
      // nearest its own pitch (pcs: her own sing-song, in the bar's chord); steps writes notes
      const flowOf = (bar, slots, steps, base, sylls, hold, own = false, arp = "") => {
        const chs = slots.map((s) => chord(Math.floor((T(bar) + s * S16f) / BAR + 1e-6)));
        const midis = steps ? slots.map((s, i) => chordStep(base, steps[i], T(bar) + s * S16f)) : null;
        return { at: T(bar) + slots[0] * S16f, slots: slots.map((s) => s - slots[0]), midis, pcs: own ? null : chs.map((c) => (CHT[c] ?? CHT.C).join(".")).join("|"), sylls, hold, arp,
          tag: `bar ${bar}, ${midis ? midis.map((m) => NN[m % 12] + (Math.floor(m / 12) - 1)).join(" ") : own ? "her own pitch" : `each syllable to the nearest tone of ${[...new Set(chs)].join(" / ")}`}` };
      };
      // her second ROUND runs up its chord and back (D5 G5 B5 G5 D5, a 16th each; --no-arp: one
      // note): run down (D5 B4 G4 B4 D5) it led "we go" in as "me now" (Whisper, 2026-12-06)
      const AROUND = [6, 7, 8, 12, 14, 16, 22, 24];   // and a ROUND · and · a ROUND · we GO (16ths from bar 74; GO on beat 3 of 75, after "two more times")
      // HER LEVEL (@jeffrey 2026-12-06: "maybe the adlibs from her are a bit too loud? … compared to
      // pruttis"): measured in the mix, her question sat 3 dB over his answer, her cheer 2.5-6 dB
      // over his lines near it, and her "and around" 2.4 dB over his in the duet. Now her
      // question and cheer are at his level, and in the duet she sits ~1.5 dB under him.
      const LINES = [
        // he asks on the left, in his own register; he answers himself on the right an octave
        // down, each half on its own beat
        // two lines now, his words: the question on the left in his own register, the answer
        // on the right an octave down — him answering himself — and the keypad out of "now!"
        // THE PROJECTOR: he found it, she asks if it still works — over the piano intro
        INTRO_TALK && { take: AD.found, bus: adR, intro: true, seed: 41, floor: 140, g: 0.8, fade: 0.08, notes: [["G4", 2]], vox: true, grid: 0.5, jumps: "0,4,7,2,9,5,12,7,4,9" },   // voxed ("their vocals need to be more aesthetivoxed")
        INTRO_TALK && { take: AD.works, child: true, bus: adL, intro: true, seed: 43, floor: 140, g: 0.8, fade: 0.08, notes: [["G4", 2]], vox: true, grid: 0.5, jumps: "0,7,4,12,9,7" },
        INTRO_TALK && { take: AD.bootF, bus: adR, intro: true, seed: 45, floor: 140, g: 0.85, fade: 0.06, notes: [["G4", 2]], vox: true, grid: 0.5, jumps: "0,4,7,12,16" },
        process.argv.includes("--now") && { take: AD.now,   /* (@jeffrey 2026-12-05: "the 'now!' in the start maybe can go away too") */ bus: adR, endAt: T(8) - 0.12, snap: false, seed: 31, floor: 140, g: 0.9, fade: 0.03, notes: [["G4", 2]], beep: true, vox: true, grid: 0.25, jumps: "12" },
        process.argv.includes("--eek") && { take: AD.squeal, child: true,   /* (@jeffrey 2026-12-04: "leave out the eeek") */ bus: adL, slot: T(16) - 0.1, seed: 7, floor: 140, g: 0.8, fade: 0.08, notes: [["G4", 2]], vox: true, grid: 0.25, jumps: "12,7,12,4,0" },
        { take: AD.askF, child: true, bus: adL, slot: T(16) + 3 * BEAT, grid: 0.25, seed: 3, floor: 140, g: 0.53, vox: true, jumps: "0,4,7,2,9,-3,12,5", fade: 0.04, notes: [["G4", 2]],
          // is it GO-ing to START a GAIN, PRUT-ti? — GO-ing on the downbeat of 17, START and PRUT on its snares, ti rising
          ...(AD.askF.endsWith("/fia/askF.wav") ? { flow: flowOf(17, [-2, -1, 0, 2, 4, 7, 8, 12, 14], null, 0, "0.31,0.45,0.69,0.96,1.50,1.62,2.03,2.39", 3) } : {}) },
        // her "yaaaaa!" cheers him back in, ending as his "i'm" starts; Prutti's "tak, smukke
        // blomst!" moves up to finish just ahead of it (--no-yaaa puts it back on the door)
        AD.yaaa && !process.argv.includes("--no-yaaa") && { take: AD.yaaa, child: true, bus: adR, endAt: T(24) + LEAD_IN - 0.03, snap: false, seed: 53, floor: 140, g: 0.57, fade: 0.06, notes: [["G4", 2]], vox: true, grid: 0.25,
          // Fia's cheer keeps its own rise, set on the nearest note (sung on one note it was
          // heard as "meow"; her own contour is heard as "yeah!")
          ...(AD.yaaa.includes("/fia/") ? { jumps: "0", keep: 1, flow: flowOf(23, [4], null, 0, "", 0, true) } : { jumps: "0,4,7,12" }) },   // (on the snare, beat 2 of 23; its own pitch — snapped to B4 it was heard as "wow")
        { take: AD.takF, bus: adL, endAt: AD.yaaa && !process.argv.includes("--no-yaaa") ? T(24) - 2.5 * BEAT : T(24) - 0.1, snap: false, seed: 37, floor: 140, g: 0.85, fade: 0.04, notes: [["G4", 2]], vox: true, grid: 0.25, jumps: "0,7,12,4,9" },
        { take: AD.yesF, bus: adR, slot: T(18), grid: 0.25, seed: 6, floor: 70, g: POP ? 1.25 : 0.85 /* (@jeffrey 2026-12-05: "a little too quiet") */, vox: true, shift: -12, jumps: "0,7,-5,12,4,-7,9,2,-3,5", fade: 0.1, dial: true, notes: [["D4", 2]] },
        { take: AD.rev, bus: adL, slot: T(72) /* "two more times" runs 4 s: from the break's downbeat it ends as "and around" begins */, grid: 0.25, seed: 19, floor: 140, g: 0.8, vox: true, jumps: "0,2,4,7,9,12,14,16", fade: 0.05, notes: [["G4", 2]], rev: true },
        { take: AD.planet, bus: adL, slot: T(80) + 2 * BEAT,   /* done before the big "room" */ grid: 0.25, seed: 23, floor: 140, g: 0.85, vox: true, jumps: "0,4,7,12,9,7,12,16", fade: 0.06, notes: [["G4", 2]] },
        { take: AD.go, bus: adL, endAt: T(84) - 0.04, grid: 0.25, seed: 33, floor: 140, g: 0.9, vox: true, jumps: "0,7,12,7,12,16", fade: 0.03, notes: [["G4", 2]] },   // "go go go!" in the stop before the last pass
        { take: AD.loop, bus: adR, slot: T(84) + 2 * BEAT, grid: 0.25, seed: 29, floor: 140, g: 0.85, vox: true, jumps: "0,7,4,12,7,9,12,16", fade: 0.05, notes: [["G4", 2]] },
        { take: AD.around, bus: adR, endAt: T(76) - 0.04, grid: 0.25, seed: 21, floor: 140, g: POP ? 1.25 : 0.85,   /* (@jeffrey 2026-12-05: "they should both be saying and around and around we go"): measured 6-10 dB under his held fly, her the lower — both up, her the more */ vox: true, jumps: "0,4,7,12,7,4,9,12", fade: 0.05, notes: [["G4", 2]] , flow: flowOf(74, AROUND, null, 0, "0.17,0.45,1.39,1.59,1.84,2.53,2.87", 4) },
        { take: AD.aroundK, child: true, bus: adL, endAt: T(76) - 0.04, grid: 0.25, seed: 21, floor: 140, g: POP ? 0.85 : 0.75, vox: true, jumps: "0,4,7,12,7,4,9,12", fade: 0.05, notes: [["G4", 2]] , ...(AD.aroundK.endsWith("/fia/around3.wav") ? { flow: flowOf(74, AROUND, null, 0, "0.31,0.48,1.26,1.69,1.85,2.42,2.61", 3, false, process.argv.includes("--no-arp") ? "" : "5:0,1,2,1,0") } : {}) },   // and her with him
        // …and at the very end, in the bedroom, Laura again, won over (@jeffrey: "adlibs in
        // the end like 'wow, i really gotta try that one'")
        { take: AD.end, bus: adL, at: T(95) + 2 * BEAT, seed: 11, floor: 140, g: 0.28, vox: true, fade: 0.3, notes: [["E4", 2], ["G4", 1], ["A4", 2], ["C5", 1], ["B4", 1], ["A4", 1], ["G4", 2]] },
        process.argv.includes("--ya") && { take: AD.yaK, child: true,   /* (@jeffrey 2026-12-04: "i dont like the laughing / ya reactions at the end") */ bus: adR, at: T(97) + BEAT, seed: 47, floor: 140, g: 0.7, fade: 0.3, notes: [["G4", 2]] },   // "ya!" and her giggle
        // (Will's doubled "yep" is gone: @jeffrey, "the 'yup' shouldn't be doubled up")
      ];
      let askEnd = T(16), chainEnd = 0;
      // THE INTRO CONVERSATION (@jeffrey 2026-12-04: "more paced out … cuter, like more rhythmic
      // … and not starting right off the bat"): the lines run on a cursor in the heard
      // timeline — bars 100-103, then bar 0 on — from a bar and a half in, each on an
      // eighth, a beat of breath after the last, and never straddling the cut at bar 104
      const EXT = 4 * BAR;
      let introCur = 0.5 * BAR;   // half a bar of piano first (a bar and a half pushed his 6.5 s line past the cut)
      const heard = (e) => (e < EXT ? T(100) + e : T(0) + (e - EXT));
      for (const L of LINES.filter(Boolean)) {
        const spec = L.notes.map(([n, e]) => `${n}:${(e * E8).toFixed(3)}`).join(",");
        // a take with its words beside it (Fia's: fia/<line>-words.json, from Whisper) is cut
        // into syllables at her word starts too, not only at loudness dips, and is not
        // silence-trimmed first (her clips are trimmed already, and the word times are theirs)
        const wordsOf = L.take.replace(/\.wav$/, "-words.json"), bounds = L.vox && wordsOf !== L.take && existsSync(wordsOf)
          ? ((w) => (Array.isArray(w) ? w : w.words)).call(null, JSON.parse(readFileSync(wordsOf, "utf8"))).filter((w) => /[a-z]/i.test(w.text)).slice(1).map((w) => (w.fromMs / 1000).toFixed(3)).join(",") : "";
        // and each syllable's attack, not its first breath, lands on the 16th (--onset: the file
        // then starts 60 ms before its first 16th, so it is placed 60 ms early, below), a child
        // never sings over A5 (--top 81), and the phone line keeps her start and drops its lost
        // packet only inside a held vowel (--placed) — every word of hers checked in, every
        // word heard out (Whisper, 2026-12-06)
        // Then (@jeffrey: "a little bit of pops in them", "the kat vox needs to be more excited /
        // in the rhythm"): her syllables fade at their pauses over her own room tone (--fades),
        // run as a steady flow on the grid (--tight), keep 60% of her own lilt, and she is raised
        // 5.5 semitones, not 4.2 — at 4.2 the tight flow lost "around" and "we go"; at 5.5 every
        // word is heard and no click is left (Whisper and a click scan, 2026-12-06)
        const kidSemis = bounds ? "5.5" : "4.2";
        const voxArgs = [...(L.child ? ["--ceil", "1100"] : []), ...(bounds ? ["--dip", "2.5", "--bounds", bounds, "--onset", "--fades", "--tight", ...(L.child ? ["--top", "81"] : [])] : []), ...(L.keep != null ? ["--keep", String(L.keep)] : bounds ? ["--keep", "0.6"] : [])];
        // its written flow (WRITTEN FLOWS, above): the cut, rhythm, notes and last length; it
        // brings its own attack timing and fades, and its phone line keeps the start
        const flowArgs = L.flow && L.vox && !process.argv.includes("--no-flow") ? ["--sylls", L.flow.sylls, "--slots", L.flow.slots.join(","), ...(L.flow.midis ? ["--midis", L.flow.midis.join(",")] : L.flow.pcs ? ["--pcs", L.flow.pcs] : []), ...(L.child ? [] : ["--low", "52"]), ...(L.flow.arp ? ["--arp", L.flow.arp] : []), "--hold", String(L.flow.hold ?? 0), ...(voxArgs.includes("--onset") ? [] : ["--onset", "--fades"])] : [];
        const key = createHash("sha1").update(JSON.stringify([L.take, spec, L.seed, L.floor, TALKY ? "talk-voip" : "sung-voip", L.vox ? readFileSync(resolve(HERE, "syllablevox.py"), "utf8") : 0, L.shift ?? 0, L.jumps ?? "", L.grid ?? 0.5, "swing", L.child ? "child4" : 0, voxArgs, bounds ? "placed" : 0, kidSemis, flowArgs])).digest("hex").slice(0, 10) + "w";   // w: the warm line
        const sung = `${WORK}/adlib-${key}-sung.wav`, call = `${WORK}/adlib-${key}-call.wav`;
        if (!existsSync(call)) {
          const src = `${WORK}/adlib-${key}-src.wav`;
          sh("ffmpeg", ["-y", "-v", "error", "-i", L.take, ...(bounds ? [] : ["-af", "silenceremove=start_periods=1:start_threshold=-45dB,areverse,silenceremove=start_periods=1:start_threshold=-45dB,areverse"]), "-ac", "1", "-ar", String(SR), src]);
          // his little girl: the whole voice up ~4 semitones, formants with it (a smaller throat)
          if (L.child) { const kid = src.replace("-src.wav", "-kid.wav"); if (sh("rubberband", ["-q", "-3", "-p", kidSemis, src, kid]).status !== 0) throw new Error("rubberband could not make the child voice"); renameSync(kid, src); }
          // PRUTTI, VOXED (@jeffrey 2026-12-04: "vox up prutti's voice a bit, pitch it around … not
          // just straight up eleven labs output … adjust / place each syllable … grok the
          // utterances"): bin/syllablevox.py finds his syllables, snaps each to a note and
          // jumps it around, and lays them on the eighth-note grid
          if (L.vox) {
            const vox = (extra) => sh(PY, [resolve(HERE, "syllablevox.py"), src, sung, "--seed", String(L.seed), "--root", "60", "--grid", String(L.grid ?? 0.5), "--shift", String(L.shift ?? 0), "--swing", "0", ...(L.jumps ? ["--jumps", L.jumps] : []), ...voxArgs, ...extra]);
            let r = vox(flowArgs);
            if (r.status === 3 && flowArgs.length) {   // this take does not cut to its written flow
              console.log(`call: ${L.take.split("/").pop()} does not cut to its written flow; placed as before`);
              writeFileSync(`${call}.noflow`, ""); r = vox([]);
            }
            if (r.status !== 0) throw new Error("syllablevox failed");
          }
          else if (TALKY) { if (sh("rubberband", ["-q", "-3", "-T", "0.88", src, sung]).status !== 0) throw new Error("rubberband could not slow the call"); }
          else if (sh(PY, [SINGER, src, sung, "--notes", spec, "--f0-floor", String(L.floor), "--f0-ceil", "900", "--vibrato-cents", "18", "--formant-db", "0", "--release-ms", "180"]).status !== 0) throw new Error("aesthetivox could not sing the call");
          if (sh(PY, [CALL, sung, call, "--seed", String(L.seed), ...(bounds || (flowArgs.length && !existsSync(`${call}.noflow`)) ? ["--placed"] : [])]).status !== 0) throw new Error("phonecall.py failed");
        }
        let y = readF32(call);
        const flowed = flowArgs.length > 0 && !existsSync(`${call}.noflow`);
        // the answer follows the question at once and is done before the first butter
        // (@jeffrey: "between the butters, or like not overlap, or like come sooner")
        let at = L.at;
        if (L.intro) {
          let e = Math.ceil(introCur / (BEAT / 2) - 1e-6) * (BEAT / 2), len = y.length / SR;
          if (e < EXT && e + len > EXT - 0.05) e = EXT + BEAT / 2;
          at = heard(e); introCur = e + len + BEAT;
        }
        if (L.endAt != null) at = L.snap === false ? L.endAt - y.length / SR : Math.floor((L.endAt - y.length / SR) / (BEAT / 2)) * (BEAT / 2);
        // each line starts on the next sixteenth of the song, so its syllables (placed on
        // the grid from its start) stay on the song's grid and in its swing (@jeffrey:
        // "make sure the adlibs are rhythmed / timed a bit so they don't throw the rhythm off")
        if (L.slot != null) { at = Math.max(L.slot, chainEnd + 0.08); at = Math.ceil(at / (BEAT / 2) - 1e-6) * (BEAT / 2); chainEnd = at + y.length / SR; }
        if (L.after) {
          at = askEnd + 0.15 + (L.lag ?? 0);
          const firstButter = T(20) + BEAT - 0.12;
          if (at + y.length / SR > firstButter) at = Math.max(askEnd - 0.4 + (L.lag ?? 0), firstButter - y.length / SR);
        }
        if (bounds && L.snap !== false) at -= 0.06;   // its first attack is 60 ms in (--onset)
        if (flowed) console.log(`call: ${L.take.split("/").pop()} sung to its written flow at ${(L.flow.at).toFixed(3)} s, ${L.flow.tag} (${call.split("/").pop()})`);
        if (flowed) {   // its first syllable's attack on its written 16th; and done by its end, if it has one
          at = L.flow.at - 0.06;
          if (L.endAt != null && at + y.length / SR > L.endAt) y = y.subarray(0, Math.max(0, Math.round((L.endAt - at) * SR)));
          if (L.slot != null) chainEnd = at + y.length / SR;
        }
        if (L.take === AD.ask) askEnd = at + y.length / SR;
        console.log(`call: ${L.take.split("/").pop().split("-")[0]} at ${at.toFixed(2)} s for ${(y.length / SR).toFixed(2)} s`);
        putf(L.bus, y, at, L.g, Math.round(0.004 * SR), y.length, Math.round(L.fade * SR));
        if (L.take === AD.end && REVEAL) {
          // THE TOY PIANO (@jeffrey 2026-12-04: "grand piano hammering at the end there that
          // sort of turns into toy piano, with a little dilly dally to follow prutti's adlibs
          // tonally around it, as if toy piano 'improvising for him'"): each note syllablevox
          // gave his last line, the toy piano answers a sixteenth behind, an octave or two up,
          // with a turn around it (the note above, the note, the note below, the note) and,
          // where he leaves room, a little run down the chord to where he went next
          const notesF = `${WORK}/adlib-${key}-sung.wav.notes.json`;
          const said = existsSync(notesF) ? JSON.parse(readFileSync(notesF, "utf8")) : [];
          const toy = (m, v) => {
            const f = 440 * 2 ** ((m - 69) / 12), n = Math.round(0.9 * SR), z = new Float32Array(n);
            // softer and further off (@jeffrey: "the toy piano is not subtle and ambient enough"):
            // the tine's bright partials down, a slower touch, a long room on it
            for (let j = 0; j < n; j++) { const t = j / SR; z[j] = v * (Math.sin(2 * Math.PI * f * t) * Math.exp(-t / 0.5) + 0.18 * Math.sin(2 * Math.PI * 3.98 * f * t) * Math.exp(-t / 0.06)) * Math.min(1, t / 0.006); }
            const w = hall(z, { room: 0.88, damp: 0.4, tail: 2 }), o2 = new Float32Array(w.length);
            for (let j = 0; j < w.length; j++) o2[j] = 0.45 * (z[j] ?? 0) + 0.9 * w[j];
            return o2;
            return z;
          };
          // (@jeffrey: "the toy piano isn't very melodic … it's more like staircasey,
          // repetitive") — so it sings a tune of its own across the bedroom, an arch that
          // rises to the high C in bar 94, comes down as Prutti talks and lands on C: each
          // strong beat snapped to the nearest tone of the bar's chord so it sits in the
          // harmony, the weak ones left as passing notes
          const NOTE = (n) => ({ C: 0, D: 2, E: 4, F: 5, G: 7, A: 9, B: 11 }[n[0]] + 12 * (+n.slice(-1) + 1));
          const PCT = { C: [0, 4, 7], F: [5, 9, 0], G: [7, 11, 2], Am: [9, 0, 4], Dm: [2, 5, 9] };
          const TUNE = [
            [92, [["E5", 0, 1.5], ["D5", 1.5, 0.5], ["C5", 2, 1], ["G5", 3, 1]]],
            [93, [["A5", 0, 1.5], ["G5", 1.5, 0.5], ["E5", 2, 1], ["D5", 3, 0.5], ["C5", 3.5, 0.5]]],
            [94, [["D5", 0, 1], ["E5", 1, 0.5], ["G5", 1.5, 0.5], ["C6", 2, 1.5], ["B5", 3.5, 0.5]]],
            [95, [["A5", 0, 1], ["G5", 1, 1], ["E5", 2, 2]]],
            [96, [["F5", 0, 1.5], ["E5", 1.5, 0.5], ["D5", 2, 1], ["G4", 3, 1]]],
            [97, [["C5", 0, 4]]],
          ];
          let count = 0;
          for (const [bar, notes] of TUNE) for (const [nm, beat, len] of notes) {
            let m = NOTE(nm);
            if (Number.isInteger(beat) && beat % 2 === 0) {
              const pcs = PCT[chord(bar)] ?? [0, 4, 7];
              let best = m; for (let d = 0; d <= 2 && pcs.indexOf(((best % 12) + 12) % 12) < 0; d++) for (const s2 of [d, -d]) if (pcs.includes(((m + s2) % 12 + 12) % 12)) { best = m + s2; break; }
              m = best;
            }
            const v = 0.45 + 0.15 * (beat === 0) + 0.1 * Math.min(1, len / 2);
            putf(toyBuf, toy(m, v), T(bar) + beat * BEAT + 0.008 * Math.sin(count * 2.3), 0.32, 0, Math.round(3 * SR), Math.round(0.5 * SR));
            count++;
          }
          void said;
          console.log(`toy piano: ${count} notes, its own tune across the bedroom`);
        }
        if (L.beep) {
          // …and he beeps it: a keypad tone (the "#" key: 941 + 1477 Hz) as his "NOW!" ends
          const n = Math.round(0.14 * SR), bp = new Float32Array(n);
          for (let i = 0; i < n; i++) { const t = i / SR; bp[i] = 0.4 * (Math.sin(2 * Math.PI * 941 * t) + Math.sin(2 * Math.PI * 1477 * t)) * Math.min(1, t / 0.003, (0.14 - t) / 0.01); }
          putf(L.bus, bp, at + y.length / SR - 0.06, 0.5, 0, n, 0);
        }
        if (L.rev) {
          // the machine revs as he says it: a motor (a buzzy saw-ish tone and its rattle)
          // climbing 60 → 220 Hz over his line and a beat past it, then dying back
          const dur = y.length / SR + BEAT, n = Math.round(dur * SR), mo = new Float32Array(n);
          let ph = 0, z = 0;
          for (let i = 0; i < n; i++) {
            const u = i / n, f = 60 * (220 / 60) ** Math.sin(Math.PI / 2 * Math.min(1, u * 1.25)) * (1 + 0.04 * Math.sin(2 * Math.PI * 7 * i / SR));
            ph = (ph + f / SR) % 1;
            const v = Math.tanh(2.5 * ((2 * ph - 1) + 0.3 * Math.sign(Math.sin(2 * Math.PI * ph * 3))));
            z += 0.25 * (v - z);
            mo[i] = z * Math.min(1, u * 6) * Math.min(1, (1 - u) * 5);
          }
          putf(adR, mo, at, 0.22, Math.round(0.02 * SR), n, Math.round(0.1 * SR));
          console.log(`call: the machine revs from ${at.toFixed(2)} s`);
        }
        if (L.dial) {
          // THE DIAL BEAT (@jeffrey 2026-12-04: "can prutti's 'now' be like a phone number call,
          // turn into a dialtone beat that's the butterfly melody"): out of his "now!", keypad
          // tones down the same phone line — each a pair of sines as a real keypad sends, the
          // low one the butterfly melody two octaves up, the high one the keypad's column
          // tone — in sixteenths and eighths after the tune's own rhythm, on the right with
          // him, under the butters to the door
          const tune = JSON.parse(readFileSync(resolve(WORK, "melody.json"), "utf8")).map(([t, n]) => [t, n]);
          const NM = { C: 0, D: 2, E: 4, F: 5, G: 7, A: 9, B: 11 }, mid = (n) => 12 * (+n.slice(-1) + 1) + NM[n[0]] + (n[1] === "#" ? 1 : 0);
          const start = at + y.length / SR - 0.12, end = T(23), COL = [1209, 1336, 1477];
          const span = tune.at(-1)[0] + 0.5, speed = 2;
          const n = Math.round((end - start) * SR), dial = new Float32Array(n);
          // BACH ON THE KEYPAD (@jeffrey 2026-12-04: "more bachian placements of the phone tone
          // melody after prutti's adlib"): a canon — the tune as dialled (the dux), the same
          // tune a beat behind and a fifth below (the comes) on the keypad's low row, each
          // statement a step lower than the last (a sequence), and from the third statement
          // the comes inverted about its first note
          const DIA = [0, 2, 4, 5, 7, 9, 11], dstep = (m, d) => { const pc = ((m % 12) + 12) % 12, oc = Math.floor(m / 12); let i = DIA.indexOf(pc); if (i < 0) return m + d; const j = i + d; return 12 * (oc + Math.floor(j / 7)) + DIA[((j % 7) + 7) % 7]; };
          const tone = (on, len, m, colHz, amp) => {
            const f1 = 440 * 2 ** ((m - 69) / 12), o = Math.round(on * SR);
            for (let j = 0; j < len * SR && o + j < n; j++) { const tt = j / SR; dial[o + j] += amp * (Math.sin(2 * Math.PI * f1 * tt) + 0.7 * Math.sin(2 * Math.PI * colHz * tt)) * Math.min(1, tt / 0.004, (len - tt) / 0.006); }
          };
          const m0 = mid(tune[0][1]) + 24;
          for (let rep = 0; rep < 6; rep++) tune.forEach(([t, nm], k) => {
            const on = rep * span / speed + t / speed, len = Math.min(0.12, ((tune[k + 1]?.[0] ?? span) - t) / speed * 0.8);
            const dux = dstep(mid(nm) + 24, -rep);
            if (on + len <= end - start) tone(on, len, dux, COL[k % 3], 0.3);
            const on2 = on + BEAT, base = dstep(dux, -4);
            const comes = rep >= 2 ? base - 2 * (base - dstep(m0, -rep - 4)) : base;
            if (on2 + len <= end - start) tone(on2, len, Math.max(55, comes), [697, 770, 852][k % 3], 0.22);
          });
          const raw = `${WORK}/dial.wav`, out = `${WORK}/dial-call.wav`;
          writeFileSync(`${WORK}/dial.f32`, Buffer.from(dial.buffer));
          sh("ffmpeg", ["-y", "-v", "error", "-f", "f32le", "-ar", String(SR), "-ac", "1", "-i", `${WORK}/dial.f32`, "-c:a", "pcm_f32le", raw]);
          if (sh(PY, [CALL, raw, out, "--seed", "13"]).status !== 0) throw new Error("phonecall.py failed on the dial");
          let d = readF32(out);
          // (@jeffrey 2026-12-05: "the beeps when prutti starts fixing are a little loud / jarring …
          // could we effect those more?"): the dialling comes from further off — a low-pass that
          // opens from 900 Hz to 2.4 kHz as it goes (the edges off every tone), a dotted-eighth
          // echo trailing each one, and 3 dB less of it
          if (POP) {
            const dl = Math.round(0.75 * BEAT * SR), z = new Float32Array(d.length + 3 * dl);
            let l1 = 0, l2 = 0;
            for (let i = 0; i < d.length; i++) { const k = 1 - Math.exp(-2 * Math.PI * (900 + 1500 * i / d.length) / SR); l1 += k * (d[i] - l1); l2 += k * (l1 - l2); z[i] = l2; }
            for (let i = dl; i < z.length; i++) z[i] += 0.42 * z[i - dl];
            d = z;
          }
          putf(L.bus, d, start, POP ? 0.36 : 0.5, Math.round(0.01 * SR), d.length, Math.round(0.2 * SR));
          console.log(`call: the dial beat from ${start.toFixed(2)} s`);
          // THE MODEM (@jeffrey 2026-12-04: "some 56k modem style squinching at the end there,
          // would be super cute"): the number dialled, the far end picks up — the answer
          // tone (2100 Hz, its phase flipped every 450 ms), the probing chirps up and down,
          // the bong-bong of the training tones, then the scrambled hiss of two modems
          // finding each other — down the same line, into the door
          {
            const m0 = T(23), mN = Math.round((T(24) - 0.05 - m0) * SR), md = new Float32Array(mN);
            let ph = 0, seedM = 3; const rn = () => { seedM = (seedM * 1103515245 + 12345) & 0x7fffffff; return seedM / 0x7fffffff * 2 - 1; };
            let lp = 0, bp = 0;
            for (let i = 0; i < mN; i++) {
              const t = i / SR, u = t / (mN / SR);
              let v = 0;
              if (u < 0.22) { ph += (POP ? 1046.5 : 2100) / SR; v = (POP ? 0.22 : 0.5) * Math.sin(   /* (@jeffrey 2026-12-05: "0:51 beep sound is too high pitched or too loud"): measured, the modem's 2100 Hz answer tone was 42% of the mix's energy there — now an octave down on C6 and under half the level */ 2 * Math.PI * ph + (Math.floor(t / 0.15) % 2 ? Math.PI : 0)); }
              else if (u < 0.42) { const k = (u - 0.22) / 0.2, f = 1200 + 1200 * Math.abs(Math.sin(Math.PI * 6 * k)); ph += f / SR; v = 0.45 * Math.sin(2 * Math.PI * ph) * (Math.sin(Math.PI * 24 * k) > -0.3 ? 1 : 0.2); }
              else if (u < 0.6) { const k = (u - 0.42) / 0.18; ph += (Math.floor(k * 6) % 2 ? 980 : 1650) / SR; v = 0.4 * Math.sin(2 * Math.PI * ph); }
              else { const n = rn(); lp += 0.35 * (n - lp); bp += 0.25 * ((n - lp) - bp); const k = (u - 0.6) / 0.4; v = (0.5 * (n - lp) + 0.4 * bp) * (0.5 + 0.5 * Math.sin(2 * Math.PI * (30 + 60 * k) * t)) * (1 - 0.6 * k); }
              md[i] = v * Math.min(1, t / 0.01, (mN / SR - t) / 0.08);
            }
            const mraw = `${WORK}/modem.wav`, mout = `${WORK}/modem-call.wav`;
            writeFileSync(`${WORK}/modem.f32`, Buffer.from(md.buffer));
            sh("ffmpeg", ["-y", "-v", "error", "-f", "f32le", "-ar", String(SR), "-ac", "1", "-i", `${WORK}/modem.f32`, "-c:a", "pcm_f32le", mraw]);
            if (sh(PY, [CALL, mraw, mout, "--seed", "17"]).status !== 0) throw new Error("phonecall.py failed on the modem");
            const mm = readF32(mout);
            putf(L.bus, mm, m0, POP ? 0.34 : 0.42, Math.round(0.01 * SR), mm.length, Math.round(0.1 * SR));
            console.log(`call: the modem from ${m0.toFixed(2)} s`);
          }
        }
      }
      // the machine powers on where the talk left off
      if (machineAt) { const on = INTRO_TALK ? Math.min(T(5) + 2 * BEAT, heard(introCur) - BEAT / 2) : T(1); await machineAt(Math.max(T(1), on)); console.log(`intro: the machine powers on at ${on.toFixed(2)} s`); }   // never later than the march's last bars: the boot needs room before "NOW!"
      console.log("call: Prutti asks and answers himself between passes 1 and 2");
    }
    if (REVEAL) {
      // BREATHS: a fake inhale before he comes in (@jeffrey 2026-12-04: "a bit of fake
      // breathing in with air"), biggest out of the break into the finale. Shaped air:
      // noise through a mouth-ish band (two resonances, ~700 Hz and ~2.4 kHz, plus a hiss
      // above), swelling over the inhale and caught off 60 ms before the downbeat
      const breath = (len, seed) => {
        const n = Math.round(len * SR), y = new Float32Array(n);
        let s0 = seed * 7919 + 1, b1 = 0, b2 = 0, a1 = 0, a2 = 0, hp = 0, prev = 0;
        const res = (f, q) => { const w = 2 * Math.PI * f / SR; return [2 * Math.exp(-w / (2 * q)) * Math.cos(w), -Math.exp(-w / q)]; };
        const [c1, d1] = res(700, 2.2), [c2, d2] = res(2400, 3);
        for (let i = 0; i < n; i++) {
          s0 = (s0 * 1103515245 + 12345) & 0x7fffffff;
          const w = s0 / 0x7fffffff - 0.5;
          const r1 = c1 * b1 + d1 * b2 + 0.12 * w; b2 = b1; b1 = r1;
          const r2 = c2 * a1 + d2 * a2 + 0.08 * w; a2 = a1; a1 = r2;
          hp = 0.92 * (hp + w - prev); prev = w;
          const t = i / n, env = Math.pow(t, 1.6) * (t > 0.93 ? (1 - t) / 0.07 : 1);   // swell, then caught
          y[i] = (r1 + r2 + 0.35 * hp) * env;
        }
        let pk = 1e-9; for (const v of y) pk = Math.max(pk, Math.abs(v));
        return y.map((v) => v / pk);
      };
      for (const [bar, len, g] of [[8, 0.55, 0.18], [24, 0.5, 0.16], [56, 0.5, 0.16], [76, 0.9, 0.3], [84, 1.1, 0.34]]) {   // the room breathes in together before the last pass
        const y = breath(len, bar);
        putf(voxStem, y, T(bar) + vocalPickup - len - 0.06, g, 0, y.length, 0);
      }
    }
    if (REVEAL) {
      // THE RAILGUN: charging under bar 75's climbing piano — a whine sweeping 150 Hz →
      // 4.8 kHz, its tremolo speeding up, swelling — cut by the stop, then the DISCHARGE on
      // the finale's downbeat: a crack of noise, a zap diving 3 kHz → 50 Hz, a sub boom
      {
        const n = Math.round(3 * BEAT * SR), y = new Float32Array(n);
        let ph = 0, tph = 0;
        for (let i = 0; i < n; i++) {
          const x = i / n, f = 150 * 2 ** (5 * x ** 1.5), trem = 6 + 34 * x * x;
          ph += f / SR; tph += trem / SR;
          const w = Math.sin(2 * Math.PI * ph) + 0.3 * (2 * (ph % 1) - 1);
          y[i] = w * (0.55 + 0.45 * Math.sin(2 * Math.PI * tph)) * (0.04 + 0.5 * x ** 2) * Math.min(1, (n - i) / (0.004 * SR));
        }
        putf(railBuf, y, T(75), 0.8, Math.round(0.01 * SR), n, 0);
        // THE BOOM WIGGLES (@jeffrey 2026-12-06: "on the 1:14 drop booooom can we have some
        // wiggle there, at the tail of the decay some pitching wiggles"; --no-wiggle is the
        // straight one): it lands on G1 dead straight, then from a quarter second in its pitch
        // starts to wobble — wider (to ±2 semitones) and faster (5 → 9 Hz) as it dies — and it
        // rings 0.7 s longer so the wobble has a tail to be heard in, an octave partial over
        // it so small speakers get the wiggle too
        const WIG = POP && !process.argv.includes("--no-wiggle");
        const m = Math.round((WIG ? 1.6 : 0.9) * SR), z = new Float32Array(m);
        let zp = 0, sub = 0, seed = 7, wp = 0;
        for (let i = 0; i < m; i++) {
          const t = i / SR;
          seed = (seed * 1103515245 + 12345) & 0x7fffffff;
          const noise = (seed / 0x7fffffff - 0.5) * Math.exp(-t / 0.03);
          zp += 3000 * Math.exp(-t / 0.05) / SR + (POP ? 49 : 50) / SR;
          const wx = WIG ? Math.max(0, Math.min(1, (t - 0.25) / 1.0)) : 0;
          wp += (5 + 4 * wx) / SR;
          sub += (POP ? 49 : 45) * 2 ** (2 * wx ** 0.7 * Math.sin(2 * Math.PI * wp) / 12) / SR;   // POP: the boom on G1 (45 Hz sat between F and F#)
          z[i] = 0.8 * noise + 0.6 * Math.sin(2 * Math.PI * zp) * Math.exp(-t / 0.12) + (0.9 * Math.sin(2 * Math.PI * sub) + (WIG ? 0.22 * wx * Math.sin(4 * Math.PI * sub) : 0)) * Math.exp(-t / (WIG ? 0.35 + 0.2 * wx : 0.35)) * Math.min(1, t / 0.003);
        }
        putf(railBuf, z, T(76), 0.9, 0, m, Math.round(0.05 * SR));
      }
      // THE DINGS: bells running up the chord in sixteenths over the riser, two octaves,
      // then a struck chord of them as the finale lands. FM bells: a sine carrier, a
      // modulator at 3.5×, the brightness falling away as the ring decays
      {
        const bell = (m, dur, v) => {
          const f = 440 * 2 ** ((m - 69) / 12), n = Math.round(dur * SR), y = new Float32Array(n);
          for (let i = 0; i < n; i++) {
            const t = i / SR, idx = 3.5 * Math.exp(-t / 0.15);
            y[i] = v * Math.sin(2 * Math.PI * f * t + idx * Math.sin(2 * Math.PI * 3.5 * f * t)) * Math.exp(-t / 0.7) * Math.min(1, t / 0.001);
          }
          return y;
        };
        const PCB = { C: [0, 4, 7], F: [5, 9, 0], G: [7, 11, 2], Am: [9, 0, 4], Dm: [2, 5, 9] };
        const pcs = PCB[chord(75)], up = []; for (let m = 72; m <= 100 && up.length < 12; m++) if (pcs.includes(m % 12)) up.push(m);
        up.forEach((m, k) => putf(dingBuf, bell(m, 0.9, 0.25 + 0.5 * k / up.length), T(75) + k * BEAT / 4, 0.7, 0, Math.round(0.9 * SR), Math.round(0.05 * SR)));
        // THE FISHIES (@jeffrey 2026-12-04: "the giant fem bells … more fractal crescendoing
        // arpeggiating flange … like they are fishies swimming in the ocean"): the landing
        // chord becomes an arpeggio of arpeggios over the finale's first four bars — eight
        // bells two beats apart, each opening four an octave up an eighth apart, each of
        // those four more an octave up again a sixteenth apart — all growing louder into
        // the shot at bar 80, then each ear's copy flanged on its own slow, wandering
        // currents and swum left and right
        // …then (@jeffrey: "pitch wing them off one another, so they have more phase shifting,
        // and spinning around, and more amplitude shifts"): each ear rings its own copy of
        // every bell, the left bent sharp and the right flat, each sliding back to true — the
        // two beat against each other as they meet; each ear goes through a sweeping
        // six-stage phaser; the pair spin round the head, faster as they climb; and their
        // levels swell and sink on two uneven currents
        const land = PCB[chord(76)], up8 = [];
        for (let m = 72; up8.length < 8; m++) if (land.includes(m % 12)) up8.push(m);
        const wing = (m, dur, v, bend) => {
          const f = 440 * 2 ** ((m - 69) / 12), n = Math.round(dur * SR), y = new Float32Array(n);
          let ph = 0, mp = 0;
          for (let i = 0; i < n; i++) {
            const t = i / SR, fi = f * 2 ** ((bend * Math.exp(-t / 0.35)) / 12), idx = 3.5 * Math.exp(-t / 0.15);
            ph += fi / SR; mp += 3.5 * fi / SR;
            y[i] = v * Math.sin(2 * Math.PI * ph + idx * Math.sin(2 * Math.PI * mp)) * Math.exp(-t / 0.7) * Math.min(1, t / 0.001);
          }
          return y;
        };
        const total = 4 * BAR, len = Math.round(4.6 * BAR * SR), seas = [new Float32Array(len), new Float32Array(len)];
        let k = 0;
        const frac = (notes, t0, span, depth) => notes.forEach((m, i) => {
          const at = t0 + (i * span) / notes.length, v = 0.2 + 0.35 * (at / total), o = Math.round(at * SR);
          const bend = 0.35 + 0.25 * Math.sin(k++ * 2.3);
          seas.forEach((sea, side) => {
            const y = wing(m, depth ? 1.4 : 0.8, v * (depth ? 1 : 0.7), side ? -bend : bend);
            for (let j = 0; j < y.length && o + j < len; j++) sea[o + j] += y[j];
          });
          if (depth > 0 && m + 12 <= 96) frac([m + 7, m + 12, m + 16, m + 19].map((q) => { while (!land.includes(q % 12)) q++; return Math.min(q, 96); }).filter((q) => q <= 96), at, span / notes.length, depth - 1);
        });
        frac(up8, 0, total, 2);
        for (const [side, sea] of seas.entries()) {
          let z = 0; const lp = 1 - Math.exp(-2 * Math.PI * 5000 / SR);
          const xs = new Float32Array(6), ys = new Float32Array(6), rate = side ? 0.23 : 0.17;
          for (let i = 0; i < len; i++) {
            z += lp * (sea[i] - z);
            const t = i / SR, sweep = 300 * 2 ** (3.5 * (0.5 + 0.5 * Math.sin(2 * Math.PI * rate * t + side * 1.9)));
            const g = (Math.tan(Math.PI * sweep / SR) - 1) / (Math.tan(Math.PI * sweep / SR) + 1);
            let x = z;
            for (let s = 0; s < 6; s++) { const y = g * x + xs[s] - g * ys[s]; xs[s] = x; ys[s] = y; x = y; }
            sea[i] = 0.6 * z + 0.6 * x;
          }
        }
        const outs = [new Float32Array(len), new Float32Array(len)];
        let spin = 0;
        for (let i = 0; i < len; i++) {
          const t = i / SR, x = Math.min(1, t / total);
          spin += 2 * Math.PI * (0.25 + 1.1 * x) / SR;
          const c = Math.cos(spin), amp = 0.7 + 0.3 * Math.sin(2 * Math.PI * 0.37 * t) * Math.sin(2 * Math.PI * 0.11 * t + 1);
          const a = seas[0][i] * amp, b = seas[1][i] * amp;
          outs[0][i] = a * (0.5 + 0.5 * c) + b * (0.5 - 0.5 * c);
          outs[1][i] = b * (0.5 + 0.5 * c) + a * (0.5 - 0.5 * c);
        }
        putf(fishL, outs[0], T(76), 0.35, 0, len, Math.round(0.6 * SR));
        putf(fishR, outs[1], T(76), 0.35, 0, len, Math.round(0.6 * SR));
      }
      // THE SHOT AT THE SHIFT (@jeffrey 2026-12-04: "at 1:24 for that drop / shift can we have a
      // gunshot / explosive type railgun shot or like bouncy spring"): where the piano turns
      // from sine to triangle (bar 80), a gun's report from rax's sim (smash-sfx.mjs), a
      // railgun zap diving after it, and a spring — a burst sent down a chain of allpasses
      // so its highs arrive first, the "pewww" of a struck spring tank, boinging away
      {
        const { report } = await import("../../../rax/smash-sfx.mjs");
        const at = T(80);
        const rep = report(3, 3, SR);
        putf(railBuf, rep, at, 0.9, 0, rep.length, Math.round(0.08 * SR));
        const m = Math.round(0.5 * SR), z = new Float32Array(m);
        let zp = 0;
        for (let i = 0; i < m; i++) { const t = i / SR; zp += (2400 * Math.exp(-t / 0.06) + 90) / SR; z[i] = 0.5 * Math.sin(2 * Math.PI * zp) * Math.exp(-t / 0.15); }
        putf(railBuf, z, at + 0.01, 0.7, 0, m, Math.round(0.05 * SR));
        // the spring: a click through 60 first-order allpasses (dispersion), fed back on itself
        const sn = Math.round(1.6 * SR), sp = new Float32Array(sn);
        sp[0] = 1;
        const stages = 60, g = -0.62, xs = new Float32Array(stages), ys = new Float32Array(stages);
        const loop = Math.round(0.037 * SR), fb = new Float32Array(sn);
        for (let i = 0; i < sn; i++) {
          let x = sp[i] + (i >= loop ? 0.72 * fb[i - loop] : 0);
          for (let k = 0; k < stages; k++) { const y = g * x + xs[k] - g * ys[k]; xs[k] = x; ys[k] = y; x = y; }
          fb[i] = x;
        }
        let pk = 1e-9; for (const v of fb) pk = Math.max(pk, Math.abs(v));
        for (let i = 0; i < sn; i++) fb[i] = (fb[i] / pk) * Math.min(1, (sn - i) / (0.4 * SR));
        putf(dingBuf, fb, at + 0.03, 0.6, 0, sn, Math.round(0.2 * SR));
      }
      // THE INTRO (@jeffrey 2026-12-04, after a few tries: "the intro where i stop at 'steps'
      // … repeat steps steps steps"; then, of stretching every phrase across the bars: the
      // stretch sounds off, too much talking). From the 2021 butterfly cosplayer TikTok
      // (6922582753372392710, the whistlegraph index copy on the assets CDN), as he said it,
      // in the waltz before the humming: a bar of the band alone, "Hey you guys", "here's
      // the steps", "steps", and a last "steeeps" (only its vowel held) ringing into the march
      {
        const ring = (y, wet) => { const w = hall(y, { room: 0.82, damp: 0.35, tail: 2 }), m = new Float32Array(w.length); for (let i = 0; i < m.length; i++) m[i] = (y[i] ?? 0) * (1 - wet) + wet * 1.5 * w[i]; return m; };
        const clip = (n) => {
          if (!(LANG && n === "hey-steps")) return readF32(resolve(HERE, `../samples/real/${n}.wav`));
          // in the language: his intro said by jeffrey-pvc (bin/i18n.mjs), trimmed of silence
          const f = `${WORK}/intro-${LANG}.wav`, src = JSON.parse(spawnSync("node", [resolve(HERE, "i18n.mjs"), LANG], { encoding: "utf8" }).stdout).intro;
          if (!existsSync(f)) sh("ffmpeg", ["-y", "-v", "error", "-i", src, "-af", "silenceremove=start_periods=1:start_threshold=-45dB,areverse,silenceremove=start_periods=1:start_threshold=-45dB,areverse", "-ac", "1", "-ar", String(SR), "-c:a", "pcm_f32le", f]);
          return readF32(f);
        };
        // …then moved to the end of the march so the last "steeeps" lands on the drop, dry
        // and up front (@jeffrey: "can't make out 'steps', it's too in the mix … more
        // upfront … start right before the chorus … so it aligns with the drop … lose some
        // of the reverb on it")
        const long = clip("steps-long").length / SR;
        // (@jeffrey: "just not stretch the opening utterance … start it so it ends and he says
        // steps right before the drop"): the whole sentence, one take, unbroken, ending a
        // breath before bar 8
        // (the clip is pitched down 4.15 semitones as cut, by aesthetivox (bin/voxshift.py, WORLD:
        // "very metallic … i'd rather use aesthetivox"), formants kept and at its own speed:
        // "way too high pitch … should be properly pitched to jeffrey's voice" — the video
        // speaks at 164 Hz, his own speaking voice, jeffrey-phonemes raw/, at 129 Hz)
        // close on the mic (@jeffrey: "the vocals there could be louder, closer up to the
        // mic"): the proximity effect — a low shelf +5 dB under 180 Hz — and a firm leveller
        const said = clip("hey-steps").length / SR, WAKE = 24, WAKE_GLITCH = 1.05;
        // (@jeffrey 2026-12-04: "when jeffreys initial voice comes in its weird … its too
        // echoy"): the TikTok's own room rides under the words, and the old upward leveller
        // (0.7 / env^0.5) lifted that tail with every gap. Now a downward expander instead:
        // fast attack, ~80 ms release, 2:1 below −20 dB of the peak, so the room between
        // words falls away and the words keep their level
        const closeUp = (y) => {
          const k = 1 - Math.exp(-2 * Math.PI * 180 / SR); let lp = 0, env = 0, g = 0;
          const z = new Float32Array(y.length);
          for (let i = 0; i < y.length; i++) { lp += k * (y[i] - lp); z[i] = y[i] + 0.78 * lp; }
          let pk = 0; for (const v of z) pk = Math.max(pk, Math.abs(v));
          const rel = Math.exp(-1 / (0.08 * SR)), att = Math.exp(-1 / (0.002 * SR)), thr = 0.1;
          for (let i = 0; i < z.length; i++) {
            const a = Math.abs(z[i]) / pk;
            env = a > env ? a : env * rel;
            const want = env >= thr ? 1 : Math.max(0.03, env / thr);   // 2:1 downward below the threshold
            g = want > g ? want + (g - want) * att : want + (g - want) * rel;
            z[i] = z[i] / pk * g * 0.42;
          }
          return z;
        };
        for (let [name, at, g, wet] of [
          // THE WAKE-UP (@jeffrey 2026-12-04: "put the hey guys after the 'fixing it now' … like
          // he is waking up again … glitching then starting"): out of the intro, after Prutti's
          // "here we go!", so "steps" glitches out onto chorus 1 (WAKE)
          ["hey-steps", T(WAKE) - 0.03 - WAKE_GLITCH - said, 3.0, 0],   // a bar later, closer to the drop, and louder; the take cut right after the "s" of "steps"   // (then: "maybe the 'hey guys' can start around 0:15")   // (then: "the opening hey guys part can start in the first few bars")   // "steps" a beat clear of the drop ("a bit too close")
        ]) {
          // smoother (@jeffrey: "the vocals there don't feel super smooth"): each line levelled
          // to the same loudness, eased in and out over 25 ms, and set in a little room
          const y = clip(name);
          let e = 0; for (let i = 0; i < y.length; i++) e += y[i] * y[i];
          const lv = 0.1 / Math.max(1e-6, Math.sqrt(e / y.length)), f = Math.round(0.025 * SR);
          const z = y.map((v, i) => v * lv * Math.min(1, i / f, (y.length - i) / f));
          // KNOBS (@jeffrey 2026-12-05: "the 0:48-:50 jeffrey samples we should chop and screw, cuz
          // its like he is twisting knobs turning on and off etc"): his sentence in sixteenths,
          // each one its own setting — played straight, screwed (the tape 3 or 5 semitones slow,
          // gliding there), chopped (its first half said twice), or switched off for a moment —
          // every slice starting where it would have, so the sentence still lands on time and
          // "steps" (the last beat) is left whole for its glitch
          const knobs = (x) => {
            const S = Math.round(BEAT / 4 * SR), out = new Float32Array(x.length), nS = Math.ceil(x.length / S), ed = Math.round(0.003 * SR);
            let rate = 1, off = false;
            for (let k = 0; k < nS; k++) {
              const h = h01(k, 611), keep = k >= nS - 5 || k < 1;
              const mode = keep ? "plain" : h < 0.2 ? "screw5" : h < 0.36 ? "screw3" : h < 0.5 && !off ? "off" : h < 0.68 ? "chop" : "plain";
              const target = mode === "screw5" ? 2 ** (-5 / 12) : mode === "screw3" ? 2 ** (-3 / 12) : 1;
              off = mode === "off";
              let p = k * S;
              for (let j = 0; j < S && k * S + j < x.length; j++) {
                rate += (target - rate) * 0.0015;
                if (mode === "chop" && j === S >> 1) p = k * S;
                const i0 = Math.floor(p), f = p - i0, v = (x[i0] ?? 0) * (1 - f) + (x[i0 + 1] ?? 0) * f;
                const e = Math.min(1, j / ed, (S - j) / ed) * (mode === "off" ? (j < S * 0.2 ? 1 - j / (S * 0.2) : 0.04) : 1);
                out[k * S + j] = v * e; p += rate;
              }
            }
            return out;
          };
          const m = name === "hey-steps" ? (POP && !process.argv.includes("--no-knobs") ? knobs(closeUp(z)) : closeUp(z)) : ring(z, Math.max(wet, 0.1));   // dry: no hall on his sentence
          // HE-HE-HE-HEY (@jeffrey 2026-12-06: "can the 'hey guys' after the fix while prutti is
          // fixing be like glitchy like he-he-he-hey guys … wildin' out percussive choppy there
          // glitching"): three hits of his "he" on the sixteenths before his "hey" — each 80 ms,
          // struck and gone in ~30 ms like a drum, coming up from crushed and low (5 bits, held
          // 4 samples, three semitones flat) to clean and in tune, as he boots; and his "hey guys"
          // itself chopped in thirty-seconds (a quarter of each off). --no-hey-stutter: as before
          const STUTTER = name === "hey-steps" && POP && !process.argv.includes("--no-hey-stutter");
          let heyOn = 0, stutterAt = [];
          if (STUTTER) {
            let pk = 0; for (const v of m) pk = Math.max(pk, Math.abs(v));
            const w = Math.round(0.005 * SR); let acc = 0;
            for (let i = 0; i < m.length; i++) { acc += m[i] * m[i] - (i >= w ? m[i - w] * m[i - w] : 0); if (Math.sqrt(Math.max(0, acc) / w) > 0.25 * pk) { heyOn = Math.max(0, i - w); break; } }
            // each hit is his whole "he": from the first breath of the "h" (3% of the peak) to 70 ms
            // into the vowel, held until the vowel, then struck away; its vowel lands on the song's
            // own sixteenths (his "hey" lies half a sixteenth off them), the last at least 70 ms
            // before his "hey"
            const rms = (i) => { let e2 = 0; for (let j = Math.max(0, i - 120); j < Math.min(m.length, i + 120); j++) e2 += m[j] * m[j]; return Math.sqrt(e2 / 240); };
            let hOn = heyOn; while (hOn > 0 && rms(hOn - 120) > 0.03 * pk) hOn -= 120;   // (5 ms of loudness, stepped back 2.5 ms at a time: a single sample crosses zero)
            hOn = Math.max(0, heyOn - Math.min(heyOn - hOn, Math.round(0.03 * SR)));   // (only its last 30 ms: with all 75 ms of "h" and 70 of vowel each hit outlasted its sixteenth and they smeared into one)
            // and his sentence moves (≤ a sixteenth later; 46 ms) so his "hey" is on a sixteenth too:
            // its stutters come evenly, he · he · he · hey (off it, the last "he" ran into his "hey")
            const S16 = BEAT / 4, src = m.slice(hOn, heyOn + Math.round(0.05 * SR)), vIn = heyOn - hOn;
            at += Math.ceil((at + heyOn / SR) / S16 - 1e-6) * S16 - (at + heyOn / SR);
            const vowel = at + heyOn / SR, gLast = Math.round(vowel / S16) * S16 - S16;
            const GR = [[5, 4, -3, 0.75], [7, 2, -1.5, 0.85], [11, 1, 0, 0.95]];   // [bits, hold, semitones, gain], far to near
            GR.forEach(([bits, hold, semi, gg], k) => {
              const ratio = 2 ** (semi / 12), q = 2 ** bits, n = Math.floor(src.length / ratio), gr = new Float32Array(n), atk = Math.round(0.002 * SR), tau = 0.025 * SR;
              let held = 0;
              const vj = Math.floor(vIn / ratio);
              for (let j = 0; j < n; j++) { if (j % hold === 0) held = Math.round((src[Math.floor(j * ratio)] ?? 0) * q) / q; gr[j] = held * Math.min(1, j / atk, (n - j) / Math.round(0.004 * SR)) * Math.exp(-Math.max(0, j - vj) / tau); }
              const t = gLast - (GR.length - 1 - k) * S16 - vj / SR; stutterAt.push(t);
              putf(heyBuf, gr, t, g * 0.9 * gg, 0, n, 0);
            });
            const g0 = heyOn, g1 = Math.min(m.length, heyOn + Math.round(4 * S16 * SR)), P = BEAT / 8 * SR, ed = Math.round(0.003 * SR);
            for (let i = g0; i < g1; i++) { const u = ((at * SR + i) % P + P) % P, onEnd = 0.75 * P; m[i] *= u < onEnd ? Math.min(1, (u + ed) / ed, (onEnd - u) / ed) : 0.05; }   // on the song's thirty-seconds
            console.log(`wake: he-he-he-hey — three "he"s (${(vIn / SR * 1000).toFixed(0)} ms of "h" each) on the sixteenths ${[2, 1, 0].map((k) => (gLast - k * S16).toFixed(2)).join(", ")} s before his "hey" at ${vowel.toFixed(2)} s, "hey guys" chopped in 32nds`);
          }
          putf(heyBuf, m, at, g * 0.9, 0, m.length, Math.round(0.4 * SR));
          if (name === "hey-steps") {
            // the machine boots back up into his sentence: relays clack in, the drive seeks, a
            // whine charges up, the fan spins, a servo turns, two boot beeps — then he speaks
            { const b = at - 1.8;
              for (const [o, f] of [[0, 1300], [0.09, 1700], [0.5, 2300]]) { const r = MACH.relay(f); putf(machBuf, r, b + o, 1, 0, r.length, 0); }
              const dv = MACH.drive(0.9, 22); putf(machBuf, dv, b + 0.15, 0.9, 0, dv.length, 0);
              const wu = MACH.whine(1.65, 60, 3200, (u) => u ** 1.6 * Math.min(1, (1 - u) * 14)); putf(machBuf, wu, b + 0.1, 0.75, 0, wu.length, Math.round(0.03 * SR));
              const fu = MACH.fan(3.4, 8, 150, (u) => Math.min(1, u * 2) * (u > 0.55 ? Math.max(0.25, 1 - (u - 0.55) * 1.7) : 1)); putf(machBuf, fu, b + 0.2, 0.6, Math.round(0.1 * SR), fu.length, Math.round(0.4 * SR));
              const sv = MACH.servo(0.4, 160, 420); putf(machBuf, sv, b + 0.95, 0.9, 0, sv.length, 0);
              const p1 = MACH.beep(1568, 0.07), p2 = MACH.beep(2093, 0.11);
              const pre = STUTTER ? (stutterAt[0] ?? at) - at : 0;   // the beeps step back ahead of his stutters
              putf(machBuf, p1, at + pre - 0.36, 1, 0, p1.length, 0); putf(machBuf, p2, at + pre - 0.25, 1, 0, p2.length, 0); }
            // "steps" glitches out (@jeffrey 2026-12-04: "can we extend the word steeeps … steps
            // should kind of glitch out"): after he says it, its "ste-" comes back in
            // sixteenths, then thirty-seconds, each a little lower and coarser, the last few
            // just the "s", up to the drop
            const cl = closeUp(z), w0 = cl.length - Math.round(0.47 * SR), w1 = cl.length - Math.round(0.12 * SR);
            const t0 = at + cl.length / SR, span = T(WAKE) - 0.03 - t0;
            let t = t0, k = 0;
            while (t < t0 + span - 0.03) {
              const step = k < 4 ? BEAT / 4 : BEAT / 8, late = k >= 10;
              const from = late ? cl.length - Math.round(0.09 * SR) : w0, len = Math.round(Math.min(step * 0.9, late ? 0.08 : (w1 - w0) / SR) * SR);
              const ratio = 2 ** (-k / 14), bits = Math.max(3, 12 - k * 0.6), q = 2 ** bits, hold = 1 + Math.floor(k / 3);
              const gr = new Float32Array(len); let held = 0;
              for (let j = 0; j < len; j++) { const v = cl[Math.floor(from + j * ratio)] ?? 0; if (j % hold === 0) held = Math.round(v * q) / q; gr[j] = held * Math.min(1, j / 24, (len - j) / 48); }
              putf(heyBuf, gr, t, g * 0.9 * (0.95 - 0.02 * k), 0, len, 0);
              t += step; k++;
            }
          }
        }
      }
      // THE HUMMING (@jeffrey 2026-12-04: "in the opening bars before his vocals start can we
      // also bring in some humming along, in jeffrey's voice, so we can get some harmonic
      // Hanson-like" thing). bin/hum.py makes his own voice hum (the colour of his sung "oo",
      // lips closed), three of him in close harmony, left / middle / right, from the waltz's
      // third bar to the drop: a held note on the bar and a pushed one on the "and" of 3, the
      // top line stepping; a hum through the waltz and the march, opening into "ooh" over
      // the march's last four bars, growing into the drop
      {
        const VOICING = { Am: [57, 60, 64], G: [55, 59, 62], F: [57, 60, 65], C: [55, 60, 64] };
        const STEP = { Am: [0, 0, 2], G: [0, 0, 2], F: [0, 0, -1], C: [0, 0, 2] };
        const parts = [[0, 8]];   // the sentence moved to the wake-up (bar 24): the humming runs to the drop   // the humming gives way at bar 4 to his sentence (0:15)   // the humming waits for his sentence (in the waltz) to finish   // the waltz and the march's first two bars; from bar 2 his spoken sentence has the room   // the humming gives way at bar 6 to his spoken lines into the drop ("it's all garbled" with both)   // after "…it goes like this" (the spoken intro runs to ~0:07)
        for (const [b0, b1] of parts) for (let v = 0; v < 3; v++) {
          const notes = [];
          for (let bar = b0; bar < b1; bar++) {
            const ch = chord(bar), m = VOICING[ch][v], x = bar >= 100 ? 0 : bar / 8;
            const open = bar >= 4 && bar < 100 ? 0.3 + 0.7 * (bar - 4) / 4 : 0;
            notes.push([(bar - b0) * BAR, 2.5 * BEAT - 0.05, m, open]);
            notes.push([(bar - b0) * BAR + 2.5 * BEAT, 1.5 * BEAT - 0.04, m + STEP[ch][v], open]);
            void x;
          }
          const nf = `${WORK}/hum-${b0}-${v}.json`, out = `${WORK}/hum-${b0}-${v}.wav`;
          const spec = JSON.stringify(notes);
          const key = createHash("sha1").update(spec).update(readFileSync(resolve(HERE, "hum.py"))).digest("hex").slice(0, 8);
          const outK = out.replace(".wav", `-${key}.wav`);
          if (!existsSync(outK)) {
            writeFileSync(nf, spec);
            if (sh(PY, [resolve(HERE, "hum.py"), resolve(WORK, "full-performance.wav"), outK, nf, "--seed", String(3 + v + b0)]).status !== 0) throw new Error("hum.py failed");
          }
          const y = readF32(outK), wet = hall(y, { room: 0.82, damp: 0.35, tail: 2 });
          const grow = (i) => { const t = i / SR, bar = b0 + t / BAR; return b0 >= 100 ? 0.3 + 0.1 * (bar - 102) : 0.45 + 0.55 * Math.min(1, bar / 8); };
          const mix = new Float32Array(wet.length);
          for (let i = 0; i < mix.length; i++) mix[i] = ((y[i] ?? 0) + 0.25 * wet[i]) * grow(i);
          putf(humBufs[v], mix, T(b0), 0.33, Math.round(0.02 * SR), mix.length, Math.round(0.4 * SR));
        }
        console.log("hum: three of him, bars 102-103 and 0-7");
      }
      // the morph's room: the summed send through the hall, once
      const wet = hall(morphSend, { room: 0.82, damp: 0.35, tail: 2.5 });
      putf(keysVerbBuf, wet, T(MORPH_VERB_FROM), 1, 0, wet.length, Math.round(0.5 * SR));
      // THE STAMP: "whistlegraph dot org", whispered close (@jeffrey: "a whistlegraph dot
      // org audio stamp … somewhere in there in the mix"), with a little of the hall on it
      const stamp = `${WORK}/stamp.wav`;
      const stampTake = JSON.parse(spawnSync("node", [resolve(HERE, "adlibs.mjs")], { encoding: "utf8" }).stdout).stamp;
      if (!existsSync(stamp)) sh("ffmpeg", ["-y", "-v", "error", "-i", stampTake, "-af", "silenceremove=start_periods=1:start_threshold=-45dB,highpass=f=120", "-ac", "1", "-ar", String(SR), "-c:a", "pcm_f32le", stamp]);
      // at the very end, over the last ringing chord (@jeffrey: "later in the song … like in
      // the last 45 seconds, where it makes sense, and have cool pitching / effects on it"):
      // the whisper, a formant-kept octave-up shadow, "dot org" diving like a tape stopping,
      // eighth-note echoes thrown left and right, and the hall behind it all
      const st = readF32(stamp);
      const upF = `${WORK}/stamp-up12.wav`;
      if (!existsSync(upF)) sh("rubberband", ["-q", "-3", "-F", "-p", "12", stamp, upF]);
      const up = readF32(upF);
      const diveFrom = Math.round(st.length * 0.62), dry = [];
      for (let pos = 0, i = 0; pos < st.length - 1; i++) {
        const k = Math.floor(pos), f = pos - k;
        const v = st[k] * (1 - f) + st[k + 1] * f + 0.35 * ((up[k] ?? 0) * (1 - f) + (up[k + 1] ?? 0) * f);
        dry.push(v);
        const into = Math.max(0, pos - diveFrom) / (st.length - diveFrom);
        pos += 1 - 0.65 * into * into;                         // the tape slows: pitch and speed fall together
      }
      const sk = Float32Array.from(dry), n0 = sk.length;
      for (let i = n0 - Math.round(0.08 * SR); i < n0; i++) sk[i] *= (n0 - i) / (0.08 * SR);
      const rms = (y) => { let a = 0, n = 0; for (const v of y) if (Math.abs(v) > 1e-4) { a += v * v; n++; } return Math.sqrt(a / Math.max(1, n)); };
      const sv = hall(sk, { room: 0.8, damp: 0.4, tail: 1.8 }), wk = 0.35 * rms(sk) / Math.max(1e-9, rms(sv));
      const sw = new Float32Array(sv.length);
      for (let i = 0; i < sw.length; i++) sw[i] = (sk[i] ?? 0) + wk * sv[i];
      const at = T(97);
      putf(wgStampBuf, sw, at, 0.9, 0, sw.length, Math.round(0.4 * SR));
      // the echoes: the end of the whisper ("dot org"), each a little darker, left, right, left
      const tailPart = sk.slice(Math.round(sk.length * 0.45));
      let echo = Float32Array.from(tailPart);
      for (let e = 1; e <= 4; e++) {
        let z = 0; const lp = 1 - Math.exp(-2 * Math.PI * (5000 / e) / SR);
        echo = echo.map((v) => (z += lp * (v - z)));
        putf(e % 2 ? adL : adR, echo, at + sk.length * 0.45 / SR + e * BEAT / 2, 0.55 * 0.6 ** e, 0, echo.length, Math.round(0.05 * SR));
      }
    }
    // THE VOICE COUNT CLIMBS (@jeffrey 2026-12-04: "keep increasing voice count … until at
    // the end we have like a big room choir of like 128 voices for the final one", and "be
    // more dramatic about introducing certain voices"). As heard in the 2:00 edit: pass 1
    // him alone, chorus 1 three, the finale six, the last pass 128. A voice's first line on
    // its entering pass comes in 3 dB hot; weeplace stops the band for the beat before each door.
    // the whistlegraph.org takes, arranged S / A / T / B by satb.py on the chorus's chords
    // (shared by the harmonies here and the room choir below)
    const takeSATB = (() => {
      let memo = null;
      return () => {
        if (memo) return memo;
        const PCSR = { C: [0, 4, 7], F: [5, 9, 0], G: [7, 11, 2], Am: [9, 0, 4], Dm: [2, 5, 9] };
        const chordsF = `${WORK}/satb-chords.json`;
        writeFileSync(chordsF, JSON.stringify(Array.from({ length: 8 }, (_, i) => [i * BAR + LEAD_IN, PCSR[chord(84 + i)]])));
        const TAKES = readdirSync(resolve(HERE, "../samples/takes")).filter((f) => f.endsWith(".wav")).sort();
        memo = TAKES.map((f) => {
          const take = resolve(HERE, "../samples/takes", f);
          const key = createHash("sha1").update(readFileSync(take)).update(readFileSync(resolve(WORK, "melody.json"))).update(readFileSync(chordsF)).update(readFileSync(resolve(HERE, "satb.py"))).digest("hex").slice(0, 10);
          const pre = `${WORK}/satb-take-${key}`;
          if (!existsSync(`${pre}-B.wav`) && sh(PY, [resolve(HERE, "satb.py"), take, resolve(WORK, "melody.json"), chordsF, pre]).status !== 0) throw new Error(`satb.py failed on take ${f}`);
          return ["S", "A", "T", "B"].map((n) => readF32(`${pre}-${n}.wav`));
        });
        return memo;
      };
    })();
    const HCOUNT = { 8: 0, 24: 2, 32: 3, 56: 4, 76: 5, 84: 5 };
    let had = 0;
    LOOP_PASSES.forEach(([bar, gain], pass) => {
      // THE FIZZLE (@jeffrey 2026-12-04: "the first 'room' can glitch / fizzle out"): in pass
      // 1 the imab machine breaks on its last word — "room" starts, then stutters in
      // thirty-second grains, each lower, coarser and quieter, and dies
      const roomAt = Math.round((14.45 + LEAD_IN) * SR);
      if (REVEAL && bar === 8) {
        putf(voxStem, choir, T(bar) + vocalPickup, gain, Math.round(0.005 * SR), roomAt, Math.round(0.01 * SR));
        const g0 = Math.round(0.16 * SR), grain = Math.round(BEAT / 8 * SR), out = new Float32Array(g0 + 14 * grain + SR);
        for (let i = 0; i < g0; i++) out[i] = choir[roomAt + i] ?? 0;
        for (let k = 0; k < 14; k++) {
          const ratio = 2 ** (-k / 9), bits = Math.max(2, 10 - k * 0.6), q = 2 ** bits, hold = 1 + Math.floor(k / 2), amp = 0.92 ** k, o = g0 + k * grain;
          let held = 0;
          for (let j = 0; j < grain; j++) {
            const x = roomAt + g0 - grain + j * ratio, i0 = Math.floor(x), v = (choir[i0] ?? 0);
            if (j % hold === 0) held = Math.round(v * q) / q;
            out[o + j] = held * amp * Math.min(1, j / 24, (grain - j) / 24);
          }
        }
        // the last breath: a crackle of static thinning out
        let seedF = 9;
        for (let j = 0; j < SR * 0.6; j++) { seedF = (seedF * 1103515245 + 12345) & 0x7fffffff; if (seedF % 997 < 12 * (1 - j / (SR * 0.6))) out[g0 + 14 * grain + j] = 0.25 * ((seedF & 1) ? 1 : -1); }
        putf(voxStem, out, T(bar) + vocalPickup + roomAt / SR, gain, 0, out.length, Math.round(0.05 * SR));
        // THE FIZZ GOES FRACTAL (@jeffrey 2026-12-06: "can the first buggy fizzzzzz also have some
        // more chorded fizz fractal fizz out"): as the grains die the fizz itself breaks apart —
        // bursts of crushed noise rung through the bar's chord (three combs on its root, third
        // and fifth); each generation twice as many bursts, half as long, a fifth higher,
        // quieter and wider, packed into half the time of the one before, until it is dust.
        // Then, the same night: "the glitches you fixed i prefer the old one … its a bit too high
        // pitched … i wanted it lower": so it falls instead — the combs start on the chord at
        // C3 and go a fourth lower each generation, the noise darker each time (2 kHz down to
        // 400 Hz), and a burst never shorter than 40 ms (a short one cannot ring a low comb),
        // so the last generations overlap into a falling buzz-roll that thins to nothing.
        // --high-fizz: the rising one; --no-fractal-fizz: the crackle alone
        const HIGHFIZZ = process.argv.includes("--high-fizz");
        if (POP && !process.argv.includes("--no-fractal-fizz")) {
          const f0t = T(bar) + vocalPickup + (roomAt + g0 + 4 * grain) / SR, D = 1.6;
          const pcs = { C: [0, 4, 7], F: [5, 9, 0], G: [7, 11, 2], Am: [9, 0, 4], Dm: [2, 5, 9] }[chord(Math.floor(f0t / BAR))] ?? [0, 4, 7];
          let sd = 77; const rnd = () => ((sd = (sd * 1103515245 + 12345) & 0x7fffffff) / 0x7fffffff) * 2 - 1;
          let bursts = 0;
          for (let gen = 0; gen < 6; gen++) {
            const w0 = D * (1 - 2 ** -gen), w1 = D * (1 - 2 ** -(gen + 1)), count = 2 ** gen, len = (w1 - w0) / count;
            const midis = pcs.map((pc) => HIGHFIZZ ? Math.min(100, 72 + pc + 7 * gen) : Math.max(28, 48 + pc - 5 * gen));
            const lpA = 1 - Math.exp(-2 * Math.PI * (1500 / (gen + 1)) / SR);   // twice over: 12 dB an octave
            for (let c = 0; c < count; c++) {
              const n = Math.round((HIGHFIZZ ? len * 0.8 : Math.max(len * 0.8, 0.04)) * SR); if (n < 64) continue;
              const over = HIGHFIZZ ? 1 : Math.max(1, n / (len * SR));   // how many overlap: they share the level
              const x = new Float32Array(n), y = new Float32Array(n), bits = 2 ** Math.max(2, 7 - gen);
              let lp = 0, lp2 = 0;
              for (let i = 0; i < n; i++) { const v = Math.round(rnd() * bits) / bits * Math.exp(-i / (n * 0.6)); lp += lpA * (v - lp); lp2 += lpA * (lp - lp2); x[i] = HIGHFIZZ ? v : lp2; }
              for (const m of midis) { const P = Math.max(2, Math.round(SR / (440 * 2 ** ((m - 69) / 12)))); const r = new Float32Array(n);
                for (let i = 0; i < n; i++) { r[i] = x[i] + (i >= P ? 0.96 * r[i - P] : 0); y[i] += r[i]; } }
              let pk = 0; for (const v of y) pk = Math.max(pk, Math.abs(v));
              for (let i = 0; i < n; i++) y[i] *= (0.5 / Math.max(1e-6, pk)) * Math.min(1, i / 24, (n - i) / 96);
              const side = (c + gen) % 2 ? glitchL : glitchR;
              putf(side, y, f0t + w0 + c * len, (HIGHFIZZ ? 2.2 : 1.1) * 0.88 ** gen / Math.sqrt(over), 0, n, Math.round(0.004 * SR)); bursts++;   // (at 0.5·0.8^gen it sat 16 dB under the grains, unheard)
            }
          }
          console.log(`fizzle: the fizz breaks into ${bursts} chorded bursts (${pcs.join(".")}), each generation twice as many, ${HIGHFIZZ ? "a fifth higher" : "a fourth lower and darker"}`);
        }
        // the machine powers down under it: its whine falls, its fan winds down, a relay drops out
        { const t0 = T(bar) + vocalPickup + roomAt / SR + 0.12;
          const wd = MACH.whine(1.9, 2400, 45, (u) => (1 - u) ** 1.4), fd = MACH.fan(2.6, 140, 6, (u) => (1 - u) ** 2);
          putf(machBuf, wd, t0, 0.8, 0, wd.length, Math.round(0.2 * SR));
          putf(machBuf, fd, t0, 0.7, Math.round(0.05 * SR), fd.length, Math.round(0.3 * SR));
          const r = MACH.relay(1400, 0.011); putf(machBuf, r, t0 + 1.7, 1, 0, r.length, 0);
          const r2 = MACH.relay(900, 0.015); putf(machBuf, r2, t0 + 1.95, 0.8, 0, r2.length, 0); }
        console.log("fizzle: the first room breaks down (the machine powers down)");
      } else putf(voxStem, choir, T(bar) + vocalPickup, gain, Math.round(0.005 * SR), choir.length, Math.round(0.025 * SR));
      const n = REVEAL ? Math.min(HCOUNT[bar] ?? pass, HARMS) : Math.min(pass, HARMS);
      for (let k = 0; k < n; k++) {
        putf(harmBufs[k], harms[k], T(bar) + vocalPickup, gain, Math.round(0.005 * SR), harms[k].length, Math.round(0.025 * SR));
        if (REVEAL && k >= had) putf(harmBufs[k], harms[k], T(bar) + vocalPickup, gain * 0.41, Math.round(0.005 * SR), Math.round(3.7 * SR), Math.round(0.4 * SR));
      }
      had = Math.max(had, n);
      // THE GLITCH (@jeffrey 2026-12-04, of the last verse: "keep that powerful chorus more,
      // but pitch and re-arpeggiate and increase the energy / glitchy energy there"): at the
      // end of each two-bar phrase his last syllable stutters in sixteenths up the chord
      // (root, third, fifth, octave …), and through the second half the whole line is
      // re-arpeggiated — every sixteenth of it pitched to the next chord tone, left, right
      if (REVEAL && bar === 84) {
        const at0 = T(84) + vocalPickup, ARP = [0, 4, 7, 12, 7, 4, 12, 16], s16 = BEAT / 4, n16 = Math.round(s16 * SR);
        const grab = (tRel, ratio) => {
          const o = Math.round(tRel * SR), y = new Float32Array(n16);
          for (let j = 0; j < n16; j++) { const x = o + j * ratio, i0 = Math.floor(x), f = x - i0; y[j] = ((choir[i0] ?? 0) * (1 - f) + (choir[i0 + 1] ?? 0) * f) * Math.min(1, j / 48, (n16 - j) / 96); }
          return y;
        };
        for (const pb of [87, 91]) {   // (two, not four: "the envelopes … too much")
          const t0 = T(pb) + 2 * BEAT, src = t0 - at0;
          for (let k = 0; k < 8; k++) putf(voxStem, grab(src, 2 ** (ARP[k] / 12)), t0 + k * s16, gain * (0.85 - 0.04 * k), 0, n16, 0);
        }
        for (let k = 0; k < 4 * 16; k++) {
          const t = T(88) + k * s16;
          if (k % 32 >= 24 && k % 32 < 32) continue;   // leave the stutters room
          putf(k % 2 ? glitchR : glitchL, grab(t - at0, 2 ** (ARP[k % 8] / 12)), t, 0.2, 0, n16, 0);   // half: it was a second flanger under the choir
        }
      }
      // THE BIG ROOM (@jeffrey 2026-12-04: "the 'room' around 1:30 gets pretty hidden … i like
      // how hard we are going, but the room should be big and loud there"): the finale's
      // last word doubled up 4 dB, an octave-up shadow, and a big hall of its own
      if (REVEAL && bar === 76) {
        const r0 = Math.round((14.40 + LEAD_IN) * SR), r1 = Math.min(choir.length, Math.round((15.6 + LEAD_IN) * SR));
        const word = choir.slice(r0, r1), at = T(76) + vocalPickup + r0 / SR;
        putf(voxStem, word, at, gain * 0.6, Math.round(0.01 * SR), word.length, Math.round(0.3 * SR));
        const wl = hall(word, { room: 0.92, damp: 0.25, tail: 3.5 }), wr = hall(word, { room: 0.92, damp: 0.25, tail: 3.5, spread: 23 });
        const r = (y) => { let a = 0; for (let i = 0; i < y.length; i += 5) a += y[i] * y[i]; return Math.sqrt(a / (y.length / 5)); }, k = 0.9 * r(word) / Math.max(1e-9, r(wl));
        putf(cathL, wl.map((v) => v * k), at, gain, 0, wl.length, Math.round(1.5 * SR));
        putf(cathR, wr.map((v) => v * k), at, gain, 0, wr.length, Math.round(1.5 * SR));
      }
      // the people in the harmonies, a bit (@jeffrey: "we can bring them into the
      // harmonies a bit"): from chorus 1, one more whistlegraph.org take each pass, each
      // singing the alto or tenor line under his harmonies, quietly, on the harmony seats
      if (REVEAL && bar >= 24 && bar < 84) {
        const people = takeSATB(), many = LANG ? 0 : Math.min(people.length, { 24: 1, 32: 2, 56: 3, 76: 4 }[bar] ?? 0);   // --lang: their English words would blur his (bin/hearing.mjs)
        for (let p = 0; p < many; p++) {
          const y = people[p][p % 2 ? 2 : 1];
          putf(harmBufs[p % Math.max(1, n)], y, T(bar) + vocalPickup + 0.006 * (p + 1), gain * 0.3, Math.round(0.01 * SR), y.length, Math.round(0.05 * SR));
        }
      }
      if (REVEAL && n > 0 && bar >= 24 && bar < 84) {
        // THE CHOIR'S SPACE GROWS: each pass's harmonies get a hall of their own, bigger
        // pass by pass — a room in chorus 1, a church by the finale (the room choir, below,
        // is the cathedral)
        const size = bar >= 76 ? [0.88, 0.3, 2.5, 0.22] : bar >= 56 ? [0.9, 0.25, 3.2, 0.35] : [0.86, 0.3, 2.2, 0.25];
        const sum = new Float32Array(Math.max(...harms.slice(0, n).map((h) => h.length)));
        for (let k = 0; k < n; k++) for (let i = 0; i < harms[k].length; i++) sum[i] += harms[k][i] / n;
        const [room, damp, tail, wet] = size;
        const cl = hall(sum, { room, damp, tail }), cr = hall(sum, { room, damp, tail, spread: 23 });
        const r0 = (y) => { let a = 0, c = 0; for (let i = 0; i < y.length; i += 9) { a += y[i] * y[i]; c++; } return Math.sqrt(a / Math.max(1, c)); };
        const ck = wet * r0(sum) / Math.max(1e-9, r0(cl));
        putf(cathL, cl.map((v) => v * ck), T(bar) + vocalPickup, gain, 0, cl.length, Math.round(1.5 * SR));
        putf(cathR, cr.map((v) => v * ck), T(bar) + vocalPickup, gain, 0, cr.length, Math.round(1.5 * SR));
      }
      if (REVEAL) {
        // "I'M A" UP FRONT (@jeffrey 2026-12-04: "the 'i'm a' parts are hard to hear, in
        // every iteration"): the hammers duck his voice, and every pass opens on a hammer.
        // Over "i'm a" (the take's first 1.95 s, before "but-") the ducks ease to a third and
        // the words get +4 dB, fading back out under "but"
        const t0 = T(bar) + vocalPickup, t1 = t0 + 1.95;
        for (let i = 0; i < SCORE.length; i++) {
          const f = SCORE[i].split(" ");
          if (f[0] === "hduck" && +f[1] >= t0 - 0.05 && +f[1] < t1) { f[2] = (+f[2] / 3).toFixed(3); SCORE[i] = f.join(" "); }
        }
        const lift = Math.round(2.1 * SR);
        putf(voxStem, choir, t0, gain * (bar === 8 ? 1.25 : 0.8), Math.round(0.005 * SR), lift, Math.round(0.3 * SR));
      }
      if (REVEAL && bar === 76) {
        // OVER THE WAVES: the finale's lead doubled an octave up, formants kept, so he
        // stays high above the piano as it turns into sine, triangle and square
        // (@jeffrey: "pitch up the vocals so they are still high above those")
        const raw = `${WORK}/finale-lead.f32`, wav = `${WORK}/finale-lead.wav`, up = `${WORK}/finale-lead-up12.wav`;
        writeFileSync(raw, Buffer.from(choir.buffer, choir.byteOffset, choir.byteLength));
        sh("ffmpeg", ["-y", "-v", "error", "-f", "f32le", "-ar", String(SR), "-ac", "1", "-i", raw, "-c:a", "pcm_f32le", wav]);
        if (sh("rubberband", ["-q", "-3", "-F", "-p", "12", wav, up]).status !== 0) throw new Error("rubberband could not lift the finale lead");
        const y = readF32(up);
        putf(voxStem, y, T(bar) + vocalPickup, gain * 0.7, Math.round(0.005 * SR), y.length, Math.round(0.025 * SR));
      }
    });
    if (REVEAL) {
      // THE ROOM: the last pass sung by 128, stood like a choir (@jeffrey 2026-12-04:
      // "spatialize it like a choir … model that classical choral arrangement out").
      // Four sections of 32 across the arc, left to right: sopranos, altos, tenors, basses. Four rows of 32: each row back is
      // later, darker and a little quieter. Every singer has their own place in the
      // section, their own lag and weight and slow pitch sway (a moving delay, so nobody
      // drifts off the beat). Then the whole choir in one hall.
      // the sections come from bin/satb.py: his pass arranged S / A / T / B on the chords
      // of bars 84-91 (sopranos and altos with women's formants, basses darker)
      const PCSR = { C: [0, 4, 7], F: [5, 9, 0], G: [7, 11, 2], Am: [9, 0, 4], Dm: [2, 5, 9] };
      const chordsF = `${WORK}/satb-chords.json`;
      writeFileSync(chordsF, JSON.stringify(Array.from({ length: 8 }, (_, i) => [i * BAR + LEAD_IN, PCSR[chord(84 + i)]])));
      const satbKey = createHash("sha1").update(readFileSync(resolve(WORK, "melody.json"))).update(readFileSync(chordsF)).update(readFileSync(resolve(WORK, `full-performance${LX}.wav`))).update(readFileSync(resolve(HERE, "satb.py"))).digest("hex").slice(0, 10);
      const satbP = `${WORK}/satb-${satbKey}`;
      if (!existsSync(`${satbP}-B.wav`) && sh(PY, [resolve(HERE, "satb.py"), resolve(WORK, `full-performance${LX}.wav`), resolve(WORK, "melody.json"), chordsF, satbP]).status !== 0) throw new Error("satb.py failed");
      const SECTIONS = ["S", "A", "T", "B"].map((n) => readF32(`${satbP}-${n}.wav`));   // seated L → R
      // THE PEOPLE (@jeffrey 2026-12-04: "i bet we have vocals of camille and alex doing this
      // whistlegraph … in whistlegraph.org … and maybe other takes? … bringing in those
      // actual human takes and harmonizing and aesthetivoxing them into the choir parts"):
      // six whistlegraph.org takes of the song — Camille (@cksuperstore), Alex
      // (@applinfreundlich), friends and him, 2020-21 — each lined up to his pass by
      // bin/aligntake.py (samples/takes/<post id>.wav) and arranged S / A / T / B by satb.py
      // the same way, so every section is sung by all of them, each singer one person
      const PEOPLE = [SECTIONS, ...takeSATB()];
      console.log(`room choir: ${PEOPLE.length} people (him + ${PEOPLE.length - 1} whistlegraph.org takes)`);
      const at0 = T(84) + vocalPickup;
      const len = Math.max(...PEOPLE.flat().map((p) => p.length)) + Math.round(0.25 * SR);
      const L = new Float32Array(len), R = new Float32Array(len), one = new Float32Array(len);
      for (let v = 0; v < 128; v++) {
        const row = v % 4, sec = Math.floor(v / 4) % SECTIONS.length, src = PEOPLE[Math.floor(v / 16) % PEOPLE.length][sec] ?? SECTIONS[sec];
        const centre = -0.9 + 1.8 * sec / (SECTIONS.length - 1);
        const pan = Math.max(-1, Math.min(1, centre + (h01(v, 905) - 0.5) * 0.3 * (1 + 0.3 * row)));
        const gl = Math.cos((pan + 1) * Math.PI / 4), gr = Math.sin((pan + 1) * Math.PI / 4);
        // more natural (@jeffrey 2026-12-04: "around 1:48 the envelopes / flanging is too much …
        // things should feel a bit more natural in the choir parts"): 128 seats share 28
        // sources, and copies of one source a few ms apart with a 1.5-4.5 ms moving delay
        // comb-filtered into a flanger. Now each copy of a source stands ≥17 ms from the
        // last (a second singer, not a notch sweep) and the sway is a singer's drift
        const copy = row + 4 * Math.floor(Math.floor(v / 16) / PEOPLE.length);   // a section's four rows share a source
        const d0 = (0.006 + 0.017 * copy + 0.008 * h01(v, 900)) * SR, A = (0.0003 + 0.0005 * h01(v, 901)) * SR;
        const f = 2 * Math.PI * (0.25 + 0.5 * h01(v, 902)) / SR, ph = 6.283 * h01(v, 903);
        const g = (0.75 + 0.5 * h01(v, 904)) * (1 - 0.13 * row);
        const lp = 1 - Math.exp(-2 * Math.PI * (7000 - 1500 * row) / SR);
        let z = 0;
        // the rows come in one after another, front row first, a bar apart, rather than
        // all 128 at once (@jeffrey: "introduced slowly … rather than big wall shifts")
        const enter = row * BAR * SR, rise = 1.5 * BAR * SR;
        for (let i = 0; i < len; i++) {
          if (i < enter) continue;
          const x = i - d0 - A * Math.sin(f * i + ph), i0 = Math.floor(x);
          const s0 = i0 >= 0 && i0 + 1 < src.length ? src[i0] + (src[i0 + 1] - src[i0]) * (x - i0) : 0;
          z += lp * (s0 - z);
          const e = Math.min(1, (i - enter) / rise);
          L[i] += e * g * gl * z; R[i] += e * g * gr * z; one[i] += e * g * z;
        }
      }
      const rmsOf = (y) => { let a = 0, n = 0; for (let i = 0; i < y.length; i += 7) if (Math.abs(y[i]) > 1e-4) { a += y[i] * y[i]; n++; } return Math.sqrt(a / Math.max(1, n)); };
      const k = rmsOf(choir) / Math.max(1e-9, rmsOf(one) / Math.SQRT2);
      // the cathedral: the room choir's own hall is the biggest in the song — longer, brighter
      // in its tail, louder against the dry (@jeffrey: "the choral parts as it extends
      // should get more cathedral-like in the spatial resonance")
      // (then: "way too much reverb on the last verse … rather just keep that powerful
      // chorus") — a smaller, drier hall
      const hl = hall(one, { room: 0.86, damp: 0.35, tail: 2 }), hr = hall(one, { room: 0.86, damp: 0.35, tail: 2, spread: 23 });
      const hk = 0.2 * rmsOf(one) / Math.max(1e-9, rmsOf(hl));
      const outL = new Float32Array(hl.length), outR = new Float32Array(hr.length);
      for (let i = 0; i < outL.length; i++) { outL[i] = k * ((L[i] ?? 0) + hk * hl[i]); outR[i] = k * ((R[i] ?? 0) + hk * hr[i]); }
      putf(roomBufs[0], outL, at0, 1.08, Math.round(0.02 * SR), outL.length, Math.round(1.5 * SR));
      putf(roomBufs[1], outR, at0, 1.08, Math.round(0.02 * SR), outR.length, Math.round(1.5 * SR));
      console.log("room choir: 128 voices, SATB, 32 a section, four rows, one hall");
    }
  } else {
    const phrase = (bar, first, last, gain) => {
      const start = Math.round(timing.syllables[first].fromMs * SR / 1000);
      const end = Math.round(timing.syllables[last].toMs * SR / 1000);
      const line = choir.subarray(start, end);
      putf(voxStem, line, T(bar), gain, Math.round(0.005 * SR), line.length, Math.round(0.025 * SR));
    };
    // First the costume in his room, then the butterfly he shows the audience.
    phrase(8, 10, 13, 0.66);
    phrase(12, 14, 19, 0.73);
    phrase(24, 0, 19, 1);
    phrase(40, 5, 9, 0.75);
    phrase(44, 14, 19, 0.77);
    phrase(56, 0, 19, 1);
    phrase(76, 0, 19, 1.08);
  }
  haveVox = true;
} else if (BACH) {
  const PCS = { C: [0, 4, 7], F: [5, 9, 0], G: [7, 11, 2], Am: [9, 0, 4], Dm: [2, 5, 9] };   // root first
  const pc = (m) => ((m % 12) + 12) % 12;
  // the classic timing: where he put each syllable in the sacred take (lyrictrack on the retimed stem,
  // the oldvox lead) — "i liked the timing of the classic one" (@jeffrey 2026-12-01; the subject's
  // rhythm at half time ran "i'm" into "a")
  const CLASSIC = JSON.parse(readFileSync(`${OUT}/imab-sacredvox.lyrics.json`, "utf8")).syllables;
  const SYL_AT = CLASSIC.map((x) => (x.fromMs - CLASSIC[0].fromMs) / 1000);
  const FIRST = CLASSIC[0].fromMs / 1000;
  const HOLD_END = (CLASSIC.at(-1).toMs - CLASSIC.at(-1).fromMs) / 1000 + 2 * BEAT;
  // C4, where he sang it (an octave up, bach4, was too high: @jeffrey 2026-12-01)
  const MEL = SUBJ.map(([, , st]) => 60 + DIAT[st % 7] + 12 * Math.floor(st / 7));
  // the whole line at oldvox's lead doors (the chorus doors); the word score sings in between
  const DOORS = CHORUS_DOORS;
  const CADS = ["sing", "warm", "gentle", "hum"];                                    // the lead's take, then the backups'
  // backup 1 a chord tone over him (a descant), backup 2 a chord tone under, backup 3 the root, G2..F#3
  const under = (m, ch, k) => {
    if (k === 3) { let r = 43; while (pc(r) !== PCS[ch][0]) r++; return r; }
    const dir = k === 1 ? 1 : -1;
    let x = m;
    do x += dir; while (!(PCS[ch].includes(pc(x)) && Math.abs(m - x) >= 3));
    return x;
  };
  const SING = `${WORK}/sing`;
  mkdirSync(SING, { recursive: true });
  const jobs = [], placed = [];
  const job = (key, cad, notes, extra = {}) => {
    if (!existsSync(`${SING}/${key}.f32`) && !jobs.some((j) => j.key === key))
      jobs.push({ key, slug: `imab-line-${cad}`, cadence: cad, starts: SYL_AT,
        notes: notes.map((m) => (Array.isArray(m) ? m : [[0, m]])),
        end_hold: HOLD_END, vib: 0.08, nat: 0.12, halo: 0, ap: 0.55, ...extra });
    return key;
  };
  // no whistle, no octave halo, less breath: bach4's lead read as wheezing (@jeffrey 2026-12-01)
  // THE LEAD doodles: a syllable held a beat or more turns to the scale step over (or, every other
  // time, under) and back, and the slides between notes are longer ("sliding the vocals around")
  const step = (m, dir) => { let x = m + dir; while (!DIAT.includes(pc(x))) x += dir; return x; };
  const slot = (i) => (i + 1 < SYL_AT.length ? SYL_AT[i + 1] - SYL_AT[i] : HOLD_END);
  let turn = 0;
  const LEADN = MEL.map((m, i) => {
    const L = slot(i);
    if (L < 0.95 * BEAT) return m;
    const n = step(m, turn++ % 2 ? -1 : 1);
    return [[0, m], [L * 0.5, n], [L * 0.72, m]];
  });
  const lead = job("imab-lead-classic", CADS[0], LEADN, { glide: 0.1 });
  // THE CANON: the line again two bars behind him, a fifth under (the subject's answer, G3 to G4), its
  // held notes moved onto the chord of their bar — his syllables come back doubled, in counterpoint
  const ANS = SUBJ.map(([, , st]) => 48 + DIAT[(st + 4) % 7] + 12 * Math.floor((st + 4) / 7));
  const near = (m, ch) => { for (let d = 0; d < 4; d++) for (const x of [m - d, m + d]) if (PCS[ch].includes(pc(x))) return x; return m; };
  // placed: [key, seconds where its first syllable lands, bus, gain]
  for (const door of DOORS) {
    placed.push([lead, T(door) + FIRST, voxStem, 1]);
    const chordAt = (t) => chord(Math.min(95, door + Math.floor((FIRST + t) / BAR)));
    const canon = ANS.map((m, i) => (slot(i) >= BEAT ? near(m, chordAt(SYL_AT[i] + 2 * BAR)) : m));
    placed.push([job(`imab-canon-${canon.join("_")}`, CADS[1], canon, { glide: 0.1 }), T(door + 2) + FIRST, choirStem, 0.42]);
    // THE BACKUPS, on his timing: a chord tone under him, and the chord's root low
    const chords = SYL_AT.map(chordAt);
    for (const k of [2, 3]) {
      const notes = MEL.map((m, i) => under(m, chords[i], k));
      placed.push([job(`imab-bk${k}-classic-${notes.join("_")}`, CADS[k], notes), T(door) + FIRST + k * 0.004, choirStem, [0, 0, 0.42, 0.36][k]]);
    }
  }
  // THE OLDVOX MAP (@jeffrey 2026-12-01: "oldvox1 … before we started today was really solid, can we
  // align to that … that should guide these dallies"). Every word the oldvox word score
  // (pop/imab/vocal-score.json) placed is sung at its bar and beat, held as long as the score
  // stretched it; words from his other takes come in the warm take's voice, the call and response.
  // Runs of consecutive syllables are sung as one phrase; where the score stacked a harmony, the
  // voice under him sings the run too
  const LYR = CLASSIC.map((x) => x.label);
  const idxOf = (label, nth = 0, from = 0) => { let c = -1; for (let i = from; i < LYR.length; i++) if (LYR[i] === label && ++c === nth) return i; return -1; };
  const TAKE_WORDS = { butterfly: ["but", "ter", "fly"], flapping: ["flap", "ping"], costume: ["cos", "tume"], room: ["room"] };
  const dur = (i) => (CLASSIC[i].toMs - CLASSIC[i].fromMs) / 1000;
  const syls = [];
  for (const ev of JSON.parse(readFileSync(resolve(HERE, "../vocal-score.json"), "utf8")).events ?? []) {
    const t0 = T(ev.bar) + ((ev.beat ?? 1) - 1) * BEAT, st = ev.stretch ?? 1;
    let idx = [], voice = 0;
    if (ev.src.startsWith("word:")) {
      const [l, n] = ev.src.slice(5).split("#"); const i = idxOf(l, Number(n ?? 0));
      if (i >= 0) idx = [i];
    } else if (ev.src.startsWith("words:")) {
      const [a, b] = ev.src.slice(6).split(".."); const ia = idxOf(a), ib = ia >= 0 ? idxOf(b, 0, ia) : -1;
      if (ib >= ia && ia >= 0) idx = Array.from({ length: ib - ia + 1 }, (_, k) => ia + k);
    } else if (ev.src.startsWith("take:")) {
      const w = TAKE_WORDS[ev.src.split(":")[2].split("#")[0].toLowerCase()];
      const ia = w ? idxOf(w[0]) : -1;
      if (ia >= 0) { idx = w.map((_, k) => ia + k); voice = 1; }
    }
    if (ev.bar >= 96 || !idx.length) continue;
    for (const i of idx) syls.push({ t: t0 + (CLASSIC[i].fromMs - CLASSIC[idx[0]].fromMs) / 1000 * st, i,
      hold: dur(i) * st, gain: ev.gain ?? 1, voice, harm: (ev.harm ?? []).length > 0 });
  }
  syls.sort((a, b) => a.t - b.t);
  const runs = [];
  for (const sy of syls) {
    const run = runs.find((r) => r.voice === sy.voice && r.open && r.syl.at(-1).i + 1 === sy.i && sy.t - r.syl.at(-1).t < 2 * BAR && sy.t > r.syl.at(-1).t);
    for (const r of runs) if (r !== run && r.voice === sy.voice) r.open = false;
    if (run) run.syl.push(sy); else runs.push({ voice: sy.voice, open: true, syl: [sy] });
  }
  for (const r of runs) {
    const t0 = r.syl[0].t, starts = r.syl.map((x) => +(x.t - t0).toFixed(4)), last = r.syl.at(-1);
    const end_hold = Math.max(0.45, last.hold + 0.25);
    const notes = r.syl.map((x) => MEL[x.i]);
    const g = r.syl.reduce((a, x) => a + x.gain, 0) / r.syl.length;
    const cad = r.voice ? CADS[1] : CADS[0];
    const sig = `${r.syl[0].i}-${r.syl.length}-${starts.join("_")}-${end_hold.toFixed(2)}`;
    placed.push([job(`imab-run-${cad}-${sig}`, cad, notes, { first: r.syl[0].i, starts, end_hold, glide: 0.1 }), t0, voxStem, g * (r.voice ? 0.75 : 0.9)]);
    if (r.syl.some((x) => x.harm)) {
      const under2 = r.syl.map((x) => under(MEL[x.i], chord(Math.min(95, Math.floor(x.t / BAR))), 2));
      placed.push([job(`imab-runbk-${sig}-${under2.join("_")}`, CADS[2], under2, { first: r.syl[0].i, starts, end_hold }), t0 + 0.006, choirStem, g * 0.4]);
    }
  }
  if (jobs.length) {
    writeFileSync(`${SING}/jobs.json`, JSON.stringify({ cache: SING, sr: SR, jobs }));
    const r = spawnSync(PY, [`${REPO}/pop/tombomb/bin/sing.py`, `${SING}/jobs.json`], { stdio: "inherit" });
    if (r.status !== 0) { console.error("✗ the singer failed"); process.exit(1); }
  }
  const sung = {};
  const take = (key) => (sung[key] ??= {
    y: (() => { const b = readFileSync(`${SING}/${key}.f32`); return new Float32Array(b.buffer, b.byteOffset, b.length >> 2).slice(); })(),
    pre: JSON.parse(readFileSync(`${SING}/${key}.json`, "utf8")).pre,
  });
  // a phrase that would start before the record does (the lead at bar 0 has its pickup) loses its first samples
  const putAt = (bus, y, t, g) => (t >= 0 ? put(bus, y, t, g) : put(bus, y.subarray(Math.ceil(-t * SR)), 0, g));
  for (const [key, at, bus, g] of placed) {
    const { y, pre } = take(key);
    putAt(bus, y, at - pre, g);
  }
  // his church, from the sung lead
  const leadWav = `${SING}/imab-lead-classic.wav`;
  if (!existsSync(leadWav)) sh("ffmpeg", ["-hide_banner", "-loglevel", "error", "-y", "-f", "f32le", "-ar", String(SR), "-ac", "1",
    "-i", `${SING}/imab-lead-classic.f32`, leadWav]);
  sh(PY, [`${REPO}/spinging/lib/vocal_bus.py`, "reverb", leadWav, `${WORK}/hb-halo-sung.wav`, "-13", "2.8"]);
  if (existsSync(`${WORK}/hb-halo-sung.wav`)) {
    const halo = readF32(`${WORK}/hb-halo-sung.wav`);
    for (const door of DOORS) putAt(haloStem, halo, T(door) + FIRST - take(lead).pre + 0.06, 1);
  }
  haveVox = true;
  console.log(`choir: the line at ${DOORS.length} doors + ${runs.length} word-score runs · ${jobs.length} new sung takes`);

  // THE STAMP: "whistlegraph dot org", said warmly, before the music box and after the last chord
  const STAMP = `${REPO}/aesthetic-computer-vault/voice/jeffrey-phonemes/phrases/imab-stamp-warm.mp3`;
  if (existsSync(STAMP)) {
    const st = readF32(STAMP);
    let pk = 0; for (const v of st) pk = Math.max(pk, Math.abs(v));
    const y = st.map((v) => v / (pk || 1));
    // up 11 dB after bach5 ("the audio stamp is too quiet", @jeffrey 2026-12-01)
    // he sings from bar 0 again (oldvox's map), so the stamp moves to the break, then the end
    put(stampBuf, y, T(72) + 0.1, 1.95);
    put(stampBuf, y, T(96) + 2 * BEAT, 1.8);
  }

  // THE BASE: a C drone tuned so C is 528 Hz once the master retunes the
  // record (below) — C2, C3, a little G3 and the 528 itself, breathing slowly
  for (let seg = 0; seg < 98; seg += 8) {
    const n = Math.floor(Math.min(8 * BAR + 2, (BARS - seg) * BAR + TAIL) * SR);
    for (const [m, g] of [[36, 0.03], [48, 0.02], [55, 0.01], [72, 0.006]])   // C2 eased: the kick and bass own the bottom
      sineTone(healBuf, T(seg), n, 440 * 2 ** ((m - 69) / 12), g * (seg < 8 ? 0.6 : 1), 2.0, 2.0, 0.07, T(seg), 0.25);
  }
}

// the follower: everything decorative leans away while the voice sings
const fo = new Float32Array(JS ? NT : 1);
if (JS) {
  const atk = 1 - Math.exp(-1 / (0.015 * SR)), rel = 1 - Math.exp(-1 / (0.25 * SR));
  let f = 0;
  for (let i = 0; i < NT; i++) {
    const e = Math.abs(voxStem[i]);
    f += (e > f ? atk : rel) * (e - f); fo[i] = f;
  }
  const nz = [];
  for (let i = 0; i < NT; i += 16) if (fo[i] > 1e-5) nz.push(fo[i]);
  nz.sort((a, b) => a - b);
  const p98 = nz[Math.floor(nz.length * 0.98)] || 1;
  for (let i = 0; i < NT; i++) fo[i] = Math.min(1, fo[i] / p98);
}

// ── THE STAGE: kick/sub/bass/vox mono; everything decorative WIDE.
// Chart stereo correlation runs 0.68–0.87 — stage for it ──────────────
const L = new Float32Array(JS ? NT : 1), R = new Float32Array(JS ? NT : 1);
const sideB = new Float32Array(JS ? NT : 1);
// Special Sign space (wannadash render.mjs): the direct voice stays dry
// on a stable equal-power pan — mono-safe — while a cheap interaural
// model (ITD + head shadow) feeds a band-limited side bus returned
// antisymmetrically in the premaster. Space as a return, not a
// replacement.
const depthFilter = (m, depth) => {
  const a = 1 - Math.exp(-2 * Math.PI * (9000 - 6500 * depth) / SR);
  const y = new Float32Array(m.length); let acc = 0;
  for (let i = 0; i < m.length; i++) { acc += a * (m[i] - acc); y[i] = acc; }
  return y;
};
// Keep the sampled pulse but leave the vowel overtones the middle of the mix.
const toneBand = { xylo: 0.32, glock: 0.20, keys: 0.46, sine: 0.24, horn: 0.26,
  stab: 0.54, stabecho: 0.40, back: 0.72, gun: 0.55, bell: 0.32, click: 0.55 };
// POP: the beat forward (the study read the hats 30 dB and the backbeat 15-20 dB under the
// piano in the finale) — the piano's own level stays where @jeffrey put it
const POPG = { kick: 1.2, sub: 1.3, back: 1.05, hat: 1.05, open: 1, shakl: 1, shakr: 1 };   // the ticks eased back from 1.6 / 1.5 / 1.4: forward, they read as early
// …and each bus given its band, in the engine (`eq`), before anything is placed: his words
// brought forward and the piano and the room choir opened under them at 3 kHz; the shaker's
// 95 Hz tone (between F# and G) cut; the bells' upper partials that sit on C# and G# dipped
const POP_EQ = [
  "vox peak 280 -1.5 1", "vox peak 3000 2.5 0.8", "vox hshelf 8500 3 0.7",
  "keys peak 3000 -3 0.7", "room0 peak 3000 -2.5 0.8", "room1 peak 3000 -2.5 0.8",
  "shakl hp 300 0 0.707", "shakr hp 300 0 0.707", "hat hshelf 7000 0.5 0.7",
  "guitL peak 3000 -3 0.7", "guitR peak 3000 -3 0.7",
  "ndL peak 554.4 -9 10", "ndR peak 554.4 -9 10", "ndL peak 830.6 -6 10", "ndR peak 830.6 -6 10",
];
let popEqWritten = false;
const addPlaced = (src, deg = 0, depth = 0, gain = 1, perSample = null, sideAmt = 0) => {
  // reveal: the piano was "way too soft" at 0.46 (@jeffrey 2026-12-04) — bring it up toward the voice
  if (TONE) gain *= (REVEAL && busName.get(src) === "keys" ? 0.9 : toneBand[busName.get(src)]) ?? 1;
  if (POP && !JS) {
    if (!popEqWritten) { popEqWritten = true; for (const line of POP_EQ) SCORE.push(`eq ${line}`); }
    gain = +(gain * (POPG[busName.get(src)] ?? 1)).toFixed(4);
  }
  if (!JS) { SCORE.push(`place ${busName.get(src)} ${deg} ${depth} ${gain} ${perSample?.tag ?? "-"} ${sideAmt}`); return; }
  let m = src;
  if (depth > 0) { m = depthFilter(m, depth); gain *= 1 - 0.25 * depth; }
  const pan = Math.max(-1, Math.min(1, deg / 40));
  const a = (Math.PI / 4) * (1 + pan);
  const gl = Math.cos(a), gr = Math.sin(a);
  const az = pan * 1.2;
  const itd = Math.round(0.00027 * SR * Math.sin(az));
  const shadow = 0.35 * Math.sin(az);
  for (let i = 0; i < m.length && i < NT; i++) {
    const e = gain * (perSample ? perSample(i) : 1);
    const v = m[i] * e;
    L[i] += v * gl; R[i] += v * gr;
    if (sideAmt) {
      const li = i + itd, ri = i - itd;
      const l = li >= 0 && li < NT ? v * (1 - shadow) : 0;
      const r = ri >= 0 && ri < NT ? v * (1 + shadow) : 0;
      sideB[i] += 0.5 * (l - r) * sideAmt;
    }
  }
};
// a texture that circles the head: equal-power pan swept by a slow LFO
const addOrbit = (src, rateHz, depthDeg, gain = 1, perSample = null, sideAmt = 0.5) => {
  const phase = Math.abs(rnd()) * Math.PI * 2;
  if (!JS) { SCORE.push(`orbit ${busName.get(src)} ${rateHz} ${depthDeg} ${gain} ${perSample?.tag ?? "-"} ${sideAmt} ${phase}`); return; }
  for (let i = 0; i < src.length && i < NT; i++) {
    const e = gain * (perSample ? perSample(i) : 1);
    const v = src[i] * e;
    if (!v) continue;
    const pan = (depthDeg / 40) * Math.sin(2 * Math.PI * rateHz * (i / SR) + phase);
    const a = (Math.PI / 4) * (1 + pan);
    L[i] += v * Math.cos(a); R[i] += v * Math.sin(a);
    if (sideAmt) sideB[i] += 0.5 * v * -Math.sin(pan * 1.2) * 0.35 * sideAmt;
  }
};
// ── VLEAN STAGING: per-layer gain by bar, ramped over one beat at each
// change. Sections: way-in 0–8 · verse1 8–20 · pre1 20–24 · chorus1 24–40
// (first full band) · verse2 40–52 (drop-back, kickless 40–44) · pre2 52–56 ·
// chorus2 56–72 · break 72–76 · finale 76–96 · close 96–98
const LEAN_G = {
  kick: (b) => b < 4 ? 0 : b < 8 ? 0.8 : b < 96 ? 1 : 0,
  sub: (b) => b < 6 ? 0 : b < 96 ? 0.7 : 0,
  bass: (b) => b < 2 ? 0 : b < 8 ? 0.8 : b < 20 ? 0.9 : b < 40 ? 1 : b < 52 ? 0.85 : b < 96 ? 1 : 0.4,
  back: (b) => b < 12 ? 0 : b < 20 ? 0.45 : b < 24 ? 0.65 : b < 40 ? 0.8 : b < 48 ? 0 : b < 52 ? 0.4 : b < 56 ? 0.65 : b < 96 ? 0.8 : 0,
  stab: (b) => b < 8 ? 0.9 : b < 24 ? 0.8 : b < 40 ? 1 : b < 52 ? 0.9 : b < 96 ? 1 : 0,
  hat: (b) => b < 4 ? 0 : b < 20 ? 0.5 : b < 24 ? 0.65 : b < 40 ? 0.8 : b < 44 ? 0.3 : b < 52 ? 0.5 : b < 96 ? 0.8 : 0,
  open: (b) => b < 24 ? 0 : b < 40 ? 0.8 : b < 56 ? 0 : b < 96 ? 0.8 : 0,
  shak: (b) => b < 20 ? 0 : b < 24 ? 0.5 : b < 40 ? 0.6 : b < 52 ? 0 : b < 56 ? 0.5 : b < 96 ? 0.65 : 0,
  wash: (b) => b < 24 ? 0 : b < 40 ? 0.7 : b < 56 ? 0 : b < 76 ? 0.8 : b < 96 ? 0.9 : 0,
  wash2: (b) => b < 56 ? 0 : b < 76 ? 0.5 : b < 96 ? 0.7 : 0,
  sine: (b) => b < 8 ? 1.0 : b < 24 ? 0.85 : b < 40 ? 0.8 : b < 56 ? 1 : b < 72 ? 0.8 : b < 76 ? 1.1 : 1.0,
  xylo: (b) => b < 76 ? 1.1 : 1.0,
  spokes: () => 0.6,
  fan: (b) => b < 56 ? 0 : 0.5,
  cards: () => 0.6,
  mat: () => 0,
  air: (b) => b < 8 ? 1 : 0.5,
};
const leanEnv = {};
if (VLEAN && !JS) {
  for (const [k, f] of Object.entries(LEAN_G))
    SCORE.push(`stage ${k} ${Array.from({ length: BARS }, (_, b) => f(b)).join(" ")}`);
  SCORE.push("vlean");
}
if (VLEAN && JS) {
  const ramp = Math.floor(BEAT * SR);
  for (const [k, f] of Object.entries(LEAN_G)) {
    const e = new Float32Array(NT);
    for (let i = 0; i < NT; i++) {
      const t = i / SR, bar = Math.min(BARS - 1, Math.floor(t / BAR));
      const into = i - Math.floor(bar * BAR * SR);
      const cur = f(bar), prev = bar > 0 ? f(bar - 1) : cur;
      e[i] = into < ramp ? prev + (cur - prev) * (into / ramp) : cur;
    }
    leanEnv[k] = e;
  }
  // no ghost pump where the kick is out
  for (let i = 0; i < NT; i++) duck[i] = 1 - (1 - duck[i]) * Math.min(1, leanEnv.kick[i] * 1.3);
}
// each gain curve carries a tag the C engine knows it by: <stage>|<curve>
const tagged = (tag, f) => Object.assign(f, { tag });
const stg = (k, f = null) => !VLEAN ? f
  : f ? tagged(`${k}|${f.tag}`, (i) => leanEnv[k][i] * f(i)) : tagged(`${k}|-`, (i) => leanEnv[k][i]);
const pump = tagged("pump", (i) => duck[i]);
const pumpVox = tagged("pumpvox", (i) => duck[i] * (1 - 0.35 * fo[i]));      // lean away from him
const voxDuck = tagged("voxduck", (i) => 1 - 0.3 * fo[i]);
const pumpVoxDuck = tagged("pumpvoxduck", (i) => pump(i) * voxDuck(i));
const pumpLight = tagged("pumplight", (i) => 1 - (1 - duck[i]) * 0.5);   // --bach: the voice breathes with the kick
const pumpLightVox = tagged("pumplightvox", (i) => pumpLight(i) * (1 - 0.22 * fo[i]));   // POP: …and 2 dB out of his way at his loudest

addPlaced(kickBuf, 0, 0, 1, stg("kick"));
addPlaced(subBuf, 0, 0, 1, stg("sub", pump));   // the sub rides the pump — classic sidechain swell
addPlaced(bassBuf, 0, 0.15, 1, stg("bass", pump));
addPlaced(backBuf, -4, 0.08, 1, stg("back", BACH ? voxDuck : null), 0.3);
addPlaced(stabBuf, -20, 0.18, 1, stg("stab", pumpVox), 0.5);
addPlaced(stabEchoBuf, 24, 0.3, 1, stg("stab", pumpVox), 0.6);
addPlaced(hatBuf, 18, 0.1, 1, stg("hat", BACH ? voxDuck : null), 0.35);
addPlaced(openBuf, -16, 0.1, 1, stg("open", BACH ? voxDuck : null), 0.4);
addPlaced(shakL, -30, 0.15, 1, stg("shak", BACH ? voxDuck : null), 0.5);
addPlaced(shakR, 30, 0.15, 1, stg("shak", BACH ? voxDuck : null), 0.5);
addPlaced(washBuf, 26, 0, 1, stg("wash", pumpVoxDuck), 0.4);
addPlaced(washBuf2, -26, 0, 1, stg("wash2", pumpVoxDuck), 0.4);
addPlaced(sineBuf, 0, 0.35, 1, stg("sine", pumpVox), 0.3);
// --reveal: the hammering carries the record (@jeffrey: "i thought the piano hammering would
// continue through") — up 3 dB, nearer the middle, riding the kick but not ducking under
// him (the hammers dip HIS voice instead, see hduck)
// …and only half the kick's pump: the full 0.85 duck emptied it on every kick ("the piano
// shouldn't dip so hard")
if (BACH) addPlaced(keysBuf, REVEAL ? -8 : -12, 0.12, REVEAL ? 1.68 : 1, POP ? pumpLightVox : REVEAL ? pumpLight : pumpVox, 0.45);
if (REVEAL) addPlaced(keysVerbBuf, 14, 0.3, 1.2, null, 0.9);
if (REVEAL) { addPlaced(railBuf, 0, 0.05, 0.9, null, 0.7); addPlaced(dingBuf, 18, 0.2, 0.8, null, 0.6); }
if (REVEAL) addPlaced(heyBuf, 4, 0.05, 1, null, 0.2);
if (REVEAL) addPlaced(machBuf, -14, 0.1, 1, null, 0.35);   // the machine, just left of him
if (REVEAL) addPlaced(eggBuf, 20, 0.15, 0.9, null, 0.4);   // the egg shaker, in the hand to his right
if (REVEAL) addPlaced(oscBuf, 0, 0.05, 1, null, 0.3);
if (REVEAL) addPlaced(clankBuf, 10, 0.1, 1, null, 0.4);
if (REVEAL) addPlaced(harpBuf, 28, 0.2, 1, null, 0.4);
if (REVEAL) { addPlaced(ndL, -50, 0.4, 1, voxDuck, 0.5); addPlaced(ndR, 50, 0.4, 1, voxDuck, 0.5); }   // the bells duck under him
if (REVEAL) { addPlaced(glitchL, -45, 0.05, 1, null, 0.4); addPlaced(glitchR, 45, 0.05, 1, null, 0.4); }
if (REVEAL) { addPlaced(guitL, -60, 0.1, 1, POP ? pumpVox : null, 0.3); addPlaced(guitR, 60, 0.1, 1, POP ? pumpVox : null, 0.3);   /* POP: the guitars pump with the kick and lean away from him */ addPlaced(rockBuf, 0, 0.05, 1, null, 0.3); }
if (REVEAL) addPlaced(toyBuf, 22, 0.5, 0.9, null, 0.6);
if (REVEAL) { addPlaced(cathL, -45, 0.3, 1, null, 0.8); addPlaced(cathR, 45, 0.3, 1, null, 0.8); addPlaced(bubL, -40, 0.1, 0.8, null, 0.8); addPlaced(bubR, 40, 0.1, 0.8, null, 0.8); }
if (REVEAL) { addPlaced(humBufs[0], -30, 0.2, 1, null, 0.4); addPlaced(humBufs[1], 0, 0.2, 1, null, 0.4); addPlaced(humBufs[2], 30, 0.2, 1, null, 0.4); }
if (REVEAL) { addPlaced(fishL, -50, 0.25, 0.9, null, 0.8); addPlaced(fishR, 50, 0.25, 0.9, null, 0.8); addPlaced(acidBuf, 0, 0.05, 0.75, pumpLight, 0.15); }
if (REVEAL) addOrbit(flyOrbBuf, 0.35, 40, 1.1, null, 0.8);   // the held "fly", going round the room   // the morph's room, off to the right and back
if (REVEAL) { addPlaced(gtrL, -38, 0.1, 0.55, pumpVox, 0.2); addPlaced(gtrR, 38, 0.1, 0.55, pumpVox, 0.2); }
addPlaced(xyloBuf, -16, 0.2, 1, stg("xylo", pumpVox), 0.5);
if (BACH) {
  addPlaced(glockBuf, 14, 0.12, 1, pumpVox, 0.5);
  addPlaced(brushBuf, -14, 0.1, 1, voxDuck, 0.4);
  addPlaced(crashBuf, 22, 0.15, 1, null, 0.6);
  addPlaced(hornBuf, 32, 0.45, 1, pump, 0.6);
  addPlaced(gunBuf, 8, 0.1, 1, voxDuck, 0.3);
  addPlaced(healBuf, 0, 0.3, 1, pump, 0.2);
  addPlaced(stampBuf, 0, 0, 1, null, 0);
}
addPlaced(clickBuf, 10, 0, 1);
addPlaced(bellBuf, 12, 0.3, 1, null, 0.4);
// the bicycle childhood, spatialized: spokes and fan circle the head,
// cards riffle from alternating wings, cloth close, air everywhere
addOrbit(texSpokes, 0.06, 34, 0.8, stg("spokes", voxDuck), 0.6);
addOrbit(texFan, 0.04, 28, 1, stg("fan", pumpVoxDuck), 0.5);
addPlaced(texCards, 30, 0.15, 0.9, stg("cards"), 0.6);
addPlaced(texMat, -8, 0.4, 0.7, stg("mat", voxDuck), 0.2);
addOrbit(texAir, 0.05, 36, 0.8, stg("air"), 0.5);

// --bach: the voice further forward (a pop mix: "where everything sits in")
// Lower the entire unison by 6 dB after the band's vocal-level match.
// --reveal: 3 dB further down (@jeffrey 2026-12-04: "the vocals are too loud vs the
// instruments"; the audit read presence 6 dB over gunrunmicro's)
const LEAD_STAGE = REVEAL ? 0.36 : 0.5;
if (STORY) SCORE.push(`stage storyLead ${LEAD_STAGE}`);
if (haveVox && !JS) SCORE.push(`voice ${PLAIN || BACH ? 1 : 0} ${VLEAN ? 1 : 0} ${REVEAL ? "storyLead|hammer" : TONE ? "storyLead|-" : STORY ? "storyLead|pumplight" : BACH ? "pumplight" : "-"} ${BACH ? 32 : PLAIN ? 20 : 10}`);
// THE CHOIR'S SEATS (reveal): a half-circle round him, in the order they join.
// Levels are relative to the lead as heard (its gain × LEAD_STAGE: a seat once read the
// gain before the stage and sat 6 dB over him), so the choir can't sink under the band's
// arithmetic again (@jeffrey 2026-12-04: "i still am only hearing one voice on every
// loop"). They pump with the kick but don't duck under him: they sing when he does.
// [deg, depth, × lead, side return]
const SEATS = [[-30, 0.15, 0.85, 0.35],   // 3rd above
  [30, 0.15, 0.8, 0.35],                  // 5th above
  [-12, 0.35, 0.8, 0.2],                  // octave below, further back
  [42, 0.25, 0.75, 0.5],                  // octave above, out to the right
  [-42, 0.25, 0.75, 0.5]];                // 10th above, out to the left
if (haveVox && !JS && REVEAL) for (const [bus, deg, depth, rel] of [["adL", -32, 0.15, 0.75], ["adR", 30, 0.15, 0.75], ["adStamp", 10, 0.05, 0.55], ["scrC", 0, 0.05, 0.9], ["scrL", -40, 0.15, 0.8], ["scrR", 40, 0.15, 0.8], ["scrO", 0, 0.3, 0.7]])
  SCORE.push(`seat ${bus} ${deg} ${depth} ${(rel * LEAD_STAGE).toFixed(4)} ${POP && (bus === "adL" || bus === "adR") ? "pumpvoxduck" : "pump"} ${bus === "adHey" ? 0 : bus.startsWith("ad") ? 0.45 : 0.3}`);   // POP: the two on the call dip 3 dB under his words
if (haveVox && !JS && REVEAL) roomBufs.forEach((b, j) =>
  SCORE.push(`seat room${j} ${ROOM_SEATS[j]} 0.1 ${(0.75 * LEAD_STAGE).toFixed(4)} - 0.3`));   // "still doesn't feel like we get to that 128 voice chorus": twice as loud, unducked
if (haveVox && !JS) harmBufs.forEach((b, k) => SCORE.push(`seat ${busName.get(b)} ${SEATS[k][0]} ${SEATS[k][1]} ${(SEATS[k][2] * LEAD_STAGE).toFixed(4)} pumphammer ${SEATS[k][3]}`));
if (haveVox && JS) {
  const rms = (a) => { let s = 0, n = 0; for (let i = 0; i < a.length; i++) if (Math.abs(a[i]) > 1e-4) { s += a[i] * a[i]; n++; } return Math.sqrt(s / Math.max(1, n)); };
  const inst = new Float32Array(NT);
  for (let i = 0; i < NT; i++) inst[i] = (L[i] + R[i]) / 2;
  const ri = rms(inst);
  const vg = (LANG ? 1.25 : 1) * Math.min(BACH ? 32 : PLAIN ? 20 : 10, (ri * (PLAIN || BACH ? 4.4 : 3.2)) / Math.max(1e-9, rms(voxStem)));   // PLAIN: the voice in front; --lang: 2 dB more, new words want hearing (bin/hearing.mjs)
  const leadCurve = BACH ? pumpLight : null;
  addPlaced(voxStem, 0, 0, vg, leadCurve);
  addPlaced(haloStem, 24, VLEAN ? 0.1 : 0.25, vg * 0.3, leadCurve);
  addPlaced(haloStem, -24, VLEAN ? 0.1 : 0.25, vg * 0.24, leadCurve);
  const cg = Math.min(8, (ri * (PLAIN || BACH ? 1.2 : VLEAN ? 1.7 : 1.3)) / Math.max(1e-9, rms(choirStem) || 1));
  if (VLEAN) {   // the angels forward and wide, breathing with the kick
    addPlaced(choirStem, 22, 0.15, cg * 0.72, pumpVox, 0.5);
    addPlaced(choirStem, -22, 0.15, cg * 0.72, pumpVox, 0.5);
  } else addPlaced(choirStem, 0, 0.3, cg, pumpVox);   // the angels pump too
  console.log(`voice: lead ×${vg.toFixed(2)} · choir ×${cg.toFixed(2)} at doors ${CHORUS_DOORS.join("/")}`);
}

// ── the side RETURN: band-limit (250–8k), breathe with the pump,
// fold antisymmetrically into the mains ───────────────────────────────
if (!JS) SCORE.push("side");
else {
  let lpLo = 0, lpHi = 0;
  const aLo = 1 - Math.exp(-2 * Math.PI * 250 / SR);
  const aHi = 1 - Math.exp(-2 * Math.PI * 8000 / SR);
  for (let i = 0; i < NT; i++) {
    lpLo += aLo * (sideB[i] - lpLo);
    lpHi += aHi * (sideB[i] - lpHi);
    const band = (lpHi - lpLo) * 0.6 * (0.5 + 0.5 * duck[i]);
    L[i] += band; R[i] -= band;
  }
}

// LEAN: the BUILD — a section trim on the whole mix so the print is a climb,
// not a wall (dB by bar, ramped over a beat): quiet angelic way in, verses
// under the choruses, the finale the loudest plateau
if (LEAN) {
  // POP: the arc drawn here rather than by the limiter. v10's print needed +10 dB into the
  // limiter to reach its level — 7-9 dB taken off the whole finale, 5-6 off chorus 1 — so
  // the limiter was levelling the sections and blunting the busiest bars. The quiet parts
  // come up (the way in, the call) and the finale down a little, and the master below
  // clips the peaks softly before a limiter that now has a dB or two to do
  const POPTRIM = (b) => !POP ? 0 : b < 4 ? 3.5 : b < 8 ? 1 : b >= 12 && b < 20 ? 2.5 : b >= 20 && b < 24 ? 1 : b >= 76 && b < 92 ? -2.3 : b >= 92 && b < 96 ? 0.5 : b >= 96 ? 1.5 : 0;
  const TRIM = (b) => TRIM0(b) + POPTRIM(b);
  const TRIM0 = (b) => b < 4 ? (REVEAL ? -1.5 : PLAIN || OLDVOX ? -4 : -8) : b < 8 ? (REVEAL ? -1 : PLAIN || OLDVOX ? -3.5 : -6) : b < 20 ? -3.5 : b < 24 ? -2 : b < 40 ? 0
    : b < 52 ? -3 : b < 56 ? -1.5 : b < 72 ? 0 : b < 76 ? (REVEAL ? -1 : -3.5) : b < 96 ? 0.8 : -2.5;
  if (!JS) SCORE.push(`trim ${Array.from({ length: INTRO_EXT ? INTRO_EXT[1] : BARS }, (_, b) => (INTRO_EXT && b >= BARS ? (POP ? 2 : -1.5) : TRIM(b))).join(" ")}`);
  const ramp = Math.floor(BEAT * SR);
  if (JS) for (let i = 0; i < NT; i++) {
    const bar = Math.min(BARS - 1, Math.floor(i / SR / BAR));
    const into = i - Math.floor(bar * BAR * SR);
    const cur = TRIM(bar), prev = bar > 0 ? TRIM(bar - 1) : cur;
    const g = 10 ** ((into < ramp ? prev + (cur - prev) * (into / ramp) : cur) / 20);
    L[i] *= g; R[i] *= g;
  }
}

// ── premaster: body-peak normalize (floor law), fade the tail ─────────
const fadeN = Math.floor((LEAN ? 1.0 : 2) * SR);
if (!JS) {
  // the C engine plays the score into the same premaster the JS mix writes
  if (REVEAL && !process.argv.includes("--no-weeplace")) {
    // WEEPLACE (bin/weeplace.mjs): the events re-placed around one another, bar by bar
    const { lines, report } = weeplace(SCORE, { BAR, SEC: (b) => (b >= 98 ? "chorus0" : SEC(b)), sungBar,
      // POP: the ticks in the piano's pocket, 3 ms into its strum, and arriving from half
      // their level over the first pass rather than three quarters
      params: POP ? { pulseWithBand: true, pulseInto: 0.003, arrive: { from: 8, to: 16, gain: 0.5 } } : {} });
    SCORE.splice(0, SCORE.length, ...lines);
    console.log(`weeplace: pocket ${report.pocket} · interlock ${report.interlock} · room ${report.room} · doubles ${report.doubles} · arrive ${report.arrive || 0} · stops ${report.stops || 0}`);
  }
  if (RELEASE) SCORE.push(`edit ${RELEASE_BARS.flat().join(" ")}${INTRO_EXT ? ` ${(BARS + TAIL / BAR).toFixed(4)}` : ""}`);
  SCORE.push(`fade ${fadeN}`, `out ${WORK}/.hitbaker.f32`);
  const scoreF = `${WORK}/hitbaker.score`;
  writeFileSync(scoreF, SCORE.join("\n") + "\n");
  const ENGINE = resolve(HERE, "../c/hitbaker");
  const SRC = resolve(HERE, "../c/hitbaker.c");
  if (!existsSync(ENGINE) || statSync(SRC).mtimeMs > statSync(ENGINE).mtimeMs)
    sh("bash", [resolve(HERE, "../c/build.sh")], { stdio: "inherit" });
  const t0 = Date.now();
  const r = spawnSync(ENGINE, [scoreF], { stdio: "inherit" });
  if (r.status !== 0) { console.error("✗ C engine failed"); process.exit(1); }
  console.log(`C engine: ${SCORE.length} score lines in ${((Date.now() - t0) / 1000).toFixed(1)} s`);
  if (REVEAL && !process.argv.includes("--no-weeplace")) {
    // SPACE (weeplace's width plan): the field shaped by the moment rather than by whatever
    // is playing (barsound read narrow / wide / medium / wide / mono). Side × per composed
    // bar, ramped over a beat, mapped through the release edit: verse 1 opens out after
    // the drop, the call stays inside, the choruses and the finale go wide, the bedroom
    // keeps a little room
    const plan = (b) => b >= 100 ? 1 : b < 8 ? 1 : b < 16 ? 1.3 : b < 24 ? 0.9 : b < 40 ? 1.1 : b < 56 ? 1.05 : b < 72 ? 1.15 : b < 76 ? 1 : b < 84 ? 1.2 : 1.25;
    const composed = []; for (const [a, z] of RELEASE ? RELEASE_BARS : [[0, 98]]) for (let b = a; b < z; b++) composed.push(b);
    const at = (ob) => plan(composed[Math.min(Math.max(ob, 0), composed.length - 1)]);
    // IMPLOSIONS and WARBLES (@jeffrey 2026-12-04: "some spatial warbling / implosions").
    // Into each door the field collapses to the middle over the last bar, then bursts out
    // wider than the plan on the downbeat and settles over two beats. In the call and under
    // the room choir the whole image warbles, sliding left and right a beat at a time.
    const doors = new Set([24, 76, 84]), warble = (b) => (b >= 16 && b < 20) || (b >= 84 && b < 92);
    const shape = (ob, into) => {
      const b = composed[Math.min(Math.max(ob, 0), composed.length - 1)], nb = composed[Math.min(ob + 1, composed.length - 1)];
      const x = into / barN;
      if (doors.has(nb) && nb === b + 1) return Math.max(0, 1 - x * x * 1.1);           // implode
      if (doors.has(b) && (ob === 0 || composed[ob - 1] === b - 1)) return 1 + 0.9 * Math.max(0, 1 - x * 2);   // burst
      return 1;
    };
    const buf = readFileSync(`${WORK}/.hitbaker.f32`), st = new Float32Array(buf.buffer, buf.byteOffset, buf.length >> 2);
    const ramp = Math.round(BEAT * SR), barN = BAR * SR;
    for (let i = 0; i < st.length >> 1; i++) {
      const ob = Math.floor(i / barN), into = i - Math.round(ob * barN), now = at(ob);
      const w = into < ramp ? at(ob - 1) + (now - at(ob - 1)) * (into / ramp) : now;
      const l = st[2 * i], r = st[2 * i + 1], m = (l + r) / 2, sd = (l - r) / 2 * w * shape(ob, into);
      let gl = 1, gr = 1;
      if (warble(composed[Math.min(ob, composed.length - 1)])) { const s = 0.3 * Math.sin(2 * Math.PI * (i / SR) / (2 * BEAT)); gl = 1 + s; gr = 1 - s; }
      st[2 * i] = (m + sd) * gl; st[2 * i + 1] = (m - sd) * gr;
    }
    // THE TEAR (@jeffrey 2026-12-05: "at 1:27-28 feels kind of almost maxxxed … maybe we could
    // '56k modem' that and glitch it in a way that feels skrillexware … like the song tears
    // into two"): measured, the squashed moment is bar 82's first two beats (a C1 sub and the
    // kick together, -6.6 dB RMS, 89% of it under 150 Hz). They stop being a full mix. Bar 82's downbeat is
    // grabbed and stuttered — eighths, then sixteenths, then thirty-seconds — down a phone
    // line (300-3400 Hz, the sample rate and the bits falling), and it tears: the left side
    // drags down a fifth as the right climbs one, a handshake of C-major tones chattering
    // between them, line noise at the end — and the record lands whole on beat three
    const tb = composed.indexOf(82);
    if (POP && tb > 0 && !process.argv.includes("--no-tear")) {
      const s0 = Math.round(tb * barN), s1 = Math.round((tb + 0.5) * barN), n = s1 - s0, bt = n / 2;
      // HIS WORDS STAY WHOLE (@jeffrey 2026-12-05: "that 56k glitch is sick but i wish i could
      // still maintain the integrity of the 'i put on' lyrics"): the engine plays the score
      // once more for the lead alone (HB_SOLO: exactly what he contributes to this mix); the
      // band under him is what tears, and he sings "i put on" over it untouched
      const leadF = `${WORK}/.lead.f32`;
      const lr = spawnSync(ENGINE, [scoreF], { stdio: "ignore", env: { ...process.env, HB_SOLO: "vox,halo,harm1,harm2,harm3,harm4,harm5", HB_SOLO_OUT: leadF } });
      if (lr.status !== 0) throw new Error("the engine could not print the lead for the tear");
      const lb = readFileSync(leadF), lead = new Float32Array(lb.buffer, lb.byteOffset, lb.length >> 2);
      const src = st.slice(2 * (s0 - Math.round(bt)), 2 * s1);          // from a beat before the tear
      for (let i = 0; i < src.length; i++) src[i] -= lead[2 * (s0 - Math.round(bt)) + i] ?? 0;
      const off = Math.round(bt);
      const TONES = [1046.5, 1318.51, 1567.98, 1975.53, 2093, 2637.02];
      const kh = 1 - Math.exp(-2 * Math.PI * 300 / SR), kl = 1 - Math.exp(-2 * Math.PI * 3400 / SR);
      const hp = [0, 0], lp = [0, 0], lp2 = [0, 0], hold = [0, 0], pos = [0, 0], ph = [0, 0];
      let slice = -1, sl0 = 0, slN = 1, tone = 0;
      // ("the put on is still hard to hear"): measured, his lead sits at -18 to -24 dB there with
      // almost nothing above 2 kHz, under a tear that fills exactly the speech band. So over
      // the tear he is 6 dB up with his top end lifted, and the tear ducks under each syllable
      const lpk = 1 - Math.exp(-2 * Math.PI * 1500 / SR), ek = [1 - Math.exp(-1 / (0.004 * SR)), 1 - Math.exp(-1 / (0.09 * SR))], ll = [0, 0];
      let lenv = 0, lmax = 1e-9;
      for (let i = 0; i < n; i++) lmax = Math.max(lmax, Math.abs(lead[2 * (s0 + i)] ?? 0), Math.abs(lead[2 * (s0 + i) + 1] ?? 0));
      for (let i = 0; i < n; i++) {
        const x = i / n, len = x < 0.5 ? bt / 2 : x < 0.75 ? bt / 4 : bt / 8, k = Math.floor(i / len);
        if (k !== slice) { slice = k; sl0 = i; slN = len; pos[0] = pos[1] = 0; tone = TONES[Math.floor(h01(81, 900, k) * TONES.length)]; }
        const into = i - sl0, edge = Math.min(1, into / (0.002 * SR), (slN - into) / (0.002 * SR));
        const la = Math.max(Math.abs(lead[2 * (s0 + i)] ?? 0), Math.abs(lead[2 * (s0 + i) + 1] ?? 0)) / lmax;
        lenv += (la > lenv ? ek[0] : ek[1]) * (la - lenv);
        const under = 1 - 0.7 * Math.min(1, lenv * 2.5);
        const deci = Math.round(6 + 10 * x), bits = 2 ** (7 - 3.5 * x);   // 8 kHz falling to 3 kHz, 7 bits falling to 3.5
        for (const c of [0, 1]) {
          const rate = 2 ** ((c ? 1 : -1) * 7 * x * x / 12);            // the tear: a fifth apart by the end
          const p = off + pos[c], j = Math.floor(p), f = p - j;
          let v = (src[2 * j + c] ?? 0) * (1 - f) + (src[2 * (j + 1) + c] ?? 0) * f;
          pos[c] += rate; if (pos[c] >= slN) pos[c] -= slN;
          if (i % deci === 0) hold[c] = Math.round(v * bits) / bits;
          v = hold[c];
          hp[c] += kh * (v - hp[c]); v -= hp[c]; lp[c] += kl * (v - lp[c]); lp2[c] += kl * (lp[c] - lp2[c]); v = lp2[c];
          ph[c] += 2 * Math.PI * tone * (c ? 1.004 : 1) * rate / SR;
          const carrier = 0.07 * (0.3 + 0.7 * x) * Math.sin(ph[c]) * (k % 2 === c || x > 0.75 ? 1 : 0.25);
          const hiss = x > 0.86 ? 0.05 * ((x - 0.86) / 0.14) * (h01(i, 901 + c) * 2 - 1) : 0;
          const lv = lead[2 * (s0 + i) + c] ?? 0; ll[c] += lpk * (lv - ll[c]);
          const his = 1.0 * lv + 0.8 * (lv - ll[c]);   // the voices (lead, harmonies, the angels) a little up and brighter over the tear
          const wet = (1.6 * v + carrier + hiss) * edge * (1 - 0.25 * x) * under + his;
          const g = Math.min(1, i / (0.004 * SR), (n - i) / (0.003 * SR));
          st[2 * (s0 + i) + c] = st[2 * (s0 + i) + c] * (1 - g) + wet * g;
        }
      }
      // his own "on" lands as the band comes back: 4 dB up with its top lifted for a beat and a third
      { const m = Math.round(1.33 * bt), up = Math.round(0.02 * SR), l2 = [0, 0];
        for (let i = 0; i < m; i++) { const g = Math.min(1, i / up, (m - i) / (6 * up)); for (const c of [0, 1]) { const lv = lead[2 * (s1 + i) + c] ?? 0; l2[c] += lpk * (lv - l2[c]); st[2 * (s1 + i) + c] += g * (0.6 * lv + 1.2 * (lv - l2[c])); } } }
      // EVERY LINE (@jeffrey 2026-12-05: "on the first utterance of 'butterfly' make sure we
      // emphasise the pronunciation", then "id love to get all the lines nailed yes"): asked
      // what it hears in each sung pass, Whisper (large-v3-turbo) got "I'm a butterfly" only
      // once the word was said up front, and nothing at all in pass 2, the finale or the room.
      // So through every sung pass the voices (lead, halo, harmonies) come up with their
      // consonants (above 2 kHz) lifted further, and the band under them comes down a little:
      // [door, voice +, consonants +, band -]
      { const k2 = 1 - Math.exp(-2 * Math.PI * 2000 / SR), up = Math.round(0.1 * SR);
        // --words <0..1> scales the whole of it (voice, consonants, the band's dip, the ride, the
        // opened consonants): 1 is v31, 0 leaves the passes as the mix had them (v24)
        const WORDS = process.argv.includes("--words") ? Math.max(0, Math.min(1.5, Number(process.argv[process.argv.indexOf("--words") + 1]))) : 1;
        for (const [door, vg, cg, bd] of [[8, 0.5, 2.2, 0.2], [16, 0.5, 2.0, 0.2], [24, 0.45, 2.0, 0.2], [76, 0.6, 2.4, 0.25], [84, 0.4, 1.8, 0.15]].map(([d, ...r]) => [d, ...r.map((v) => v * WORDS)])) {
          const ob = composed.indexOf(door); if (ob < 0) continue;
          const a = Math.max(0, Math.round(ob * barN - 0.1 * SR)), z = Math.min(st.length >> 1, Math.round((ob + 8) * barN)), l2 = [0, 0];
          // RIDDEN: measured in the source, "flapping" is sung 6-10 dB under "butterfly" and
          // "guys" (the word Whisper kept losing). So the voice is ridden like a fader — its
          // level followed (30 ms up, 200 ms down), the quiet words brought up toward the
          // pass's loud ones by up to 7 dB (half the gap), silences and breaths left alone
          let ccPrev = 0;
          const ride = new Float32Array(z - a), ka = 1 - Math.exp(-1 / (0.03 * SR)), kr = 1 - Math.exp(-1 / (0.2 * SR)), ks = 1 - Math.exp(-1 / (0.05 * SR)), lvls = [];
          { let e = 0; for (let i = a; i < z; i++) { const v = Math.max(Math.abs(lead[2 * i] ?? 0), Math.abs(lead[2 * i + 1] ?? 0)); e += (v > e ? ka : kr) * (v - e); ride[i - a] = e; if ((i & 255) === 0 && e > 1e-4) lvls.push(e); }
            lvls.sort((p, q) => p - q); const ref = lvls[Math.floor(lvls.length * 0.75)] || 1; let r = 1;
            for (let i = 0; i < ride.length; i++) { const e = ride[i], want = e > 0.04 * ref ? Math.max(1, Math.min(2.25, Math.sqrt(ref / e))) : 1; r += ks * (want - r); ride[i] = r; } }
          // THE CONSONANTS THAT CARRY IT: across six listens Whisper never once heard "flapping"
          // ("my way", "fly away", "funny") — in the source its "fl" is 44 dB down and its "p" a
          // 15 ms tick. So those moments (and the "b" and "f" of butterfly) are opened by hand,
          // at the same place in every pass: the voice up to 10 dB more for the length of the
          // consonant, the band ducked 4 dB under it  [pass seconds from, to]
          const CONS = [[3.83, 3.98], [4.75, 4.94]],   /* only flapping's "fl" and "p": opening butterfly's "b" and "f" too made Whisper hear "fly-fly" */ p0c = ob * barN - 0.06 * SR, ce = Math.round(0.012 * SR);
          const cons = (i) => { let m = 0; for (const [f, t] of CONS) { const x = Math.min((i - (p0c + f * SR)) / ce, ((p0c + t * SR) - i) / ce); if (x > 0) m = Math.max(m, Math.min(1, x)); } return m; };
          for (let i = a; i < z; i++) {
            const g = Math.min(1, (i - a) / up, (z - i) / up) * (i >= s0 - up && i < s1 + 1.4 * bt ? Math.min(1, Math.max(0, (s0 - i) / up), Math.max(0, (i - s1 - 1.33 * bt) / up)) : 1);   // the tear has its own voice
            for (const c of [0, 1]) { const lv = lead[2 * i + c] ?? 0; l2[c] += k2 * (lv - l2[c]); if (g > 0) { const cc = c ? ccPrev : (ccPrev = WORDS * cons(i)), rr = (1 + (ride[i - a] - 1) * g * WORDS) * (1 + 2.2 * cc * g); st[2 * i + c] = (st[2 * i + c] - lv) * (1 - bd * g) * (1 - 0.37 * cc * g) + lv * rr * (1 + vg * g) + cg * g * rr * (lv - l2[c]); } }
          }
        }
        console.log(`every line: the voices up front through all five sung passes (--words ${WORDS})`); }
      { const b8 = composed.indexOf(8);
        if (b8 > 0) {
          // SAID TWICE ("so it doesnt get confused with [another word] … we could enforce it with
          // another recording of jeffrey's voice from imab whistlegraph where he says butterfly"):
          // his own words from another take of the whistlegraph (7335667959647456555, already on
          // the tune's notes) laid under the first "butterfly" and "flapping" as a double, each
          // word set on the lead's own — "butter" (take 1.22 s → pass 1.97 s), "fly" 45 ms later
          // so its f lands with his, "flap" from its fl, "ping" from its p — at the level his
          // own "butter" has there. (Whisper puts the take's butterfly at 0.84-2.76 s and its
          // flapping at 2.76-4.44; a first cut that read the syllables one too early laid
          // "flap" under his "fly", and Whisper heard "fly-fly" and "firefighting".)
          const tkF = resolve(OUT, "imab-set-7335667959647456555.wav");
          if (existsSync(tkF) && !process.argv.includes("--no-double")) {
            const tk = readF32(tkF), p0 = b8 * barN - 0.06 * SR;
            let k = 0;
            for (const [from, to, at, fo, up2 = 1] of [[1.22, 1.945, 1.97, 0.02], [1.945, 2.62, 2.74, 0.08], [2.53, 3.40, 3.84, 0.06, 1.5], [3.45, 4.30, 4.76, 0.08, 1.4]]) {   // "flap" and "ping" well up: his own are the quiet ones
              const c0 = Math.round(from * SR), n = Math.round((to - from) * SR), o = Math.round(p0 + at * SR);
              if (!k) { let el = 0, ed = 0; for (let j = 0; j < n; j++) { const lv = ((lead[2 * (o + j)] ?? 0) + (lead[2 * (o + j) + 1] ?? 0)) / 2; el += lv * lv; ed += (tk[c0 + j] ?? 0) ** 2; } k = Math.sqrt(el / Math.max(1e-12, ed)); }
              for (let j = 0; j < n; j++) { const v = k * up2 * (tk[c0 + j] ?? 0) * Math.min(1, j / (0.012 * SR), (n - j) / (fo * SR)); st[2 * (o + j)] += v; st[2 * (o + j) + 1] += v; }
            }
            console.log(`butterfly: "butterfly" and "flapping" doubled with take 7335 (gain ${k.toFixed(2)})`);
          }
          console.log("butterfly: the first one said up front (voice +3.5 dB, consonants lifted, band -2 dB)");
        } }
      // THE "JUST" (@jeffrey 2026-12-06: "the first 'just' doesnt really sound like just …
      // maybe we can work on the sung just"; --no-just leaves it). The take sings "it's just",
      // but its "it's" is a 60 ms blip (7.60-7.75 s into the pass) and its "j" only a hiss,
      // 15-25 dB under the band (7.75-7.89 s), right before the held G — so the held vowel
      // arrived with no "j" on it. In every sung pass (the same take, the same place) the
      // "it's" comes up 6 dB, the "j" 12 dB in its hiss band (above 1.5 kHz), and the band
      // dips 5 dB under the "j" so it lands  [from s, to s, voice +, hiss +, band dip]
      // …then, the same night: "i prefer the old just too … this one is too airy". So it is off;
      // --just puts it back
      if (POP && process.argv.includes("--just")) {
        const kj = 1 - Math.exp(-2 * Math.PI * 1500 / SR), ce = Math.round(0.012 * SR), SPANS = [[7.60, 7.75, 1.0, 0.6, 0.15], [7.75, 7.89, 0.4, 3.0, 0.45]];
        let n = 0;
        for (const door of [8, 24, 76, 84]) {
          const ob = composed.indexOf(door); if (ob < 0) continue;
          const p0 = ob * barN - 0.06 * SR, l2 = [0, 0];
          const a = Math.round(p0 + 7.5 * SR), z = Math.round(p0 + 8.0 * SR);
          for (let i = a; i < z && i < (st.length >> 1); i++) {
            let vg = 0, hg = 0, bd = 0;
            for (const [f, t, v, h, d] of SPANS) { const x = Math.min((i - (p0 + f * SR)) / ce, ((p0 + t * SR) - i) / ce); if (x > 0) { const m = Math.min(1, x); vg = Math.max(vg, v * m); hg = Math.max(hg, h * m); bd = Math.max(bd, d * m); } }
            for (const c of [0, 1]) { const lv = lead[2 * i + c] ?? 0; l2[c] += kj * (lv - l2[c]); if (vg || hg || bd) st[2 * i + c] = (st[2 * i + c] - lv) * (1 - bd) + lv * (1 + vg) + hg * (lv - l2[c]); }
          }
          n++;
        }
        console.log(`just: "it's" and the "j" brought out in ${n} passes`);
      }
      console.log(`tear: bar 82's first two beats down a 56k line, torn a fifth apart (${(s0 / SR).toFixed(2)}-${(s1 / SR).toFixed(2)} s engine time)`);
    }
    // THE BODY (same note): measured, 1.2-6 kHz falls 7-9 dB when the guitars leave at bar 92
    // while the top above 12 kHz stays — air over a hole. Through bars 92-93 the mix gets
    // 4 dB back at 2.4 kHz and 4 dB less above 11 kHz, eased in over a beat and out over bar 94
    const bb = composed.indexOf(92);
    if (POP && bb > 0 && !process.argv.includes("--no-body")) {
      const a = Math.round(bb * barN), z = Math.min(st.length >> 1, Math.round((bb + 3) * barN)), fin = Math.round(BEAT * SR), fout = Math.round(barN);
      const co = (type, f, db, q) => { const A = 10 ** (db / 40), w = 2 * Math.PI * f / SR, c = Math.cos(w), al = Math.sin(w) / (2 * q); let b0, b1, b2, a0, a1, a2;
        if (type === "peak") { b0 = 1 + al * A; b1 = -2 * c; b2 = 1 - al * A; a0 = 1 + al / A; a1 = -2 * c; a2 = 1 - al / A; }
        else { const s2 = 2 * Math.sqrt(A) * al; b0 = A * ((A + 1) + (A - 1) * c + s2); b1 = -2 * A * ((A - 1) + (A + 1) * c); b2 = A * ((A + 1) + (A - 1) * c - s2); a0 = (A + 1) - (A - 1) * c + s2; a1 = 2 * ((A - 1) - (A + 1) * c); a2 = (A + 1) - (A - 1) * c - s2; }
        return [b0 / a0, b1 / a0, b2 / a0, a1 / a0, a2 / a0]; };
      for (const c of [0, 1]) {
        const wet = new Float32Array(z - a); for (let i = a; i < z; i++) wet[i - a] = st[2 * i + c];
        for (const [b0, b1, b2, a1, a2] of [co("peak", 2400, 4, 0.7), co("shelf", 11000, -4, 0.7)]) { let x1 = 0, x2 = 0, y1 = 0, y2 = 0; for (let i = 0; i < wet.length; i++) { const x = wet[i], y = b0 * x + b1 * x1 + b2 * x2 - a1 * y1 - a2 * y2; x2 = x1; x1 = x; y2 = y1; y1 = y; wet[i] = y; } }
        for (let i = a; i < z; i++) { const g = Math.min(1, (i - a) / fin, (z - i) / fout); st[2 * i + c] = st[2 * i + c] * (1 - g) + wet[i - a] * g; }
      }
      console.log("body: bars 92-93 get their presence back, the top eased");
    }
    // THE LIFT (@jeffrey 2026-12-04: "we could also pitch up the whole last verse"): from the
    // room choir's downbeat to the end, everything goes up a whole step — the old last-chorus
    // key change, out of the stop before it. The mix from there is shifted as one (rubberband,
    // its finer engine, length kept), crossfaded in over 20 ms right on the downbeat
    const LIFT = 2, from = composed.indexOf(84);
    if (from > 0 && !process.argv.includes("--no-lift")) {
      const s0 = Math.round(from * barN) - Math.round(0.01 * SR), tail = st.subarray(2 * s0);
      const raw = `${WORK}/lift-in.f32`, inW = `${WORK}/lift-in.wav`, outW = `${WORK}/lift-out.wav`;
      writeFileSync(raw, Buffer.from(tail.buffer, tail.byteOffset, tail.byteLength));
      sh("ffmpeg", ["-y", "-v", "error", "-f", "f32le", "-ar", String(SR), "-ac", "2", "-i", raw, "-c:a", "pcm_f32le", inW]);
      if (sh("rubberband", ["-q", "-3", "-p", String(LIFT), inW, outW]).status !== 0) throw new Error("rubberband could not lift the last verse");
      const up = spawnSync("ffmpeg", ["-v", "error", "-i", outW, "-f", "f32le", "-ac", "2", "-ar", String(SR), "pipe:1"], { maxBuffer: 1 << 30 }).stdout;
      const u = new Float32Array(up.buffer, up.byteOffset, up.length >> 2), xf = Math.round(0.02 * SR);
      for (let i = 0; i < tail.length >> 1; i++) {
        const g = Math.min(1, i / xf);
        for (const c of [0, 1]) tail[2 * i + c] = tail[2 * i + c] * (1 - g) + (u[2 * i + c] ?? 0) * g;
      }
      console.log(`lift: the last verse and ending up ${LIFT} semitones from ${(s0 / SR).toFixed(1)} s`);
    }
    // THE RPM (@jeffrey 2026-12-04, instead of the swing: "if anything we should be speeding
    // up rpm dynamically a bit there, maybe powering through"): from bar 16 the platter
    // speeds up — tempo and pitch together, as a deck does — easing to +3% by chorus 1,
    // holding through it, and braking back to speed over the last beat of bar 31 into the
    // break. Everything after comes a little earlier; the end is padded
    // ONE TEMPO (@jeffrey 2026-12-06: "draw a rhythmic bpm throughline through the whole
    // track so we can ensure it's highly DJ'able"): the deck's speed-up moved the tempo with
    // the pitch — 3% fast through chorus 1 and 2.5% over the butters — so no beat grid held
    // from one end of the record to the other. The platter still rises, but only in pitch
    // (rubberband, a pitch map over each ride, the length kept to the sample): every bar is
    // the same length from the first downbeat to the last. --rpm-tempo is the old deck.
    const RPM_TEMPO = process.argv.includes("--rpm-tempo");
    if (!RPM_TEMPO && !process.argv.includes("--no-rpm")) {
      const b16 = composed.indexOf(16), b24 = composed.indexOf(24), b31 = composed.indexOf(31), b72 = composed.indexOf(72), b76 = composed.indexOf(76);
      const ride = (a, z, semis, tag) => {
        const pad = Math.round(0.25 * SR), s0 = Math.max(0, a - pad), s1 = Math.min(st.length >> 1, z + pad), seg = st.subarray(2 * s0, 2 * s1);
        const raw = `${WORK}/rpm-${tag}.f32`, inW = `${WORK}/rpm-${tag}-in.wav`, outW = `${WORK}/rpm-${tag}-out.wav`, mapF = `${WORK}/rpm-${tag}.map`;
        writeFileSync(raw, Buffer.from(seg.buffer, seg.byteOffset, seg.byteLength));
        sh("ffmpeg", ["-y", "-v", "error", "-f", "f32le", "-ar", String(SR), "-ac", "2", "-i", raw, "-c:a", "pcm_f32le", inW]);
        const lines = []; for (let f = 0; f < s1 - s0; f += 1024) lines.push(`${f} ${semis(Math.min(1, Math.max(0, (s0 + f - a) / (z - a)))).toFixed(4)}`);
        writeFileSync(mapF, lines.join("\n") + "\n");
        if (sh("rubberband", ["-q", "-3", "-t", "1", "--pitchmap", mapF, inW, outW]).status !== 0) throw new Error("rubberband could not ride the pitch");
        const up = spawnSync("ffmpeg", ["-v", "error", "-i", outW, "-f", "f32le", "-ac", "2", "-ar", String(SR), "pipe:1"], { maxBuffer: 1 << 30 }).stdout;
        const u = new Float32Array(up.buffer, up.byteOffset, up.length >> 2), n = seg.length >> 1, xf = Math.round(0.02 * SR);
        for (let i = 0; i < n; i++) { const g = Math.min(1, Math.max(0, (i - (a - s0) + xf) / xf), Math.max(0, ((z - s0) + xf - i) / xf)); for (const c of [0, 1]) seg[2 * i + c] = seg[2 * i + c] * (1 - g) + (u[2 * i + c] ?? 0) * g; }
      };
      const ST3 = 12 * Math.log2(1.03), ST25 = 12 * Math.log2(1.025);
      if (b16 > 0 && b24 > 0 && b31 > 0) {
        const span = (b31 + 1 - b16) * barN, up = (b24 - b16) * barN / span, brake = (b31 + 0.75 - b16) * barN / span;
        ride(Math.round(b16 * barN), Math.round((b31 + 1) * barN), (x) => x < up ? ST3 * (0.5 - 0.5 * Math.cos(Math.PI * x / up)) : x < brake ? ST3 : ST3 * (1 - (x - brake) / (1 - brake)), "a");
      }
      if (b72 > 0 && b76 > 0) ride(Math.round(b72 * barN), Math.round(b76 * barN), (x) => ST25 * x ** 1.5, "b");
      console.log("rpm: the pitch rides up (+3% into chorus 1, +2.5% over the butters), the tempo holds");
    }
    if (RPM_TEMPO && !process.argv.includes("--no-rpm")) {
      const b16 = composed.indexOf(16), b24 = composed.indexOf(24), b31 = composed.indexOf(31);
      if (b16 > 0 && b24 > 0 && b31 > 0) {
        const n = st.length >> 1, src = st.slice(), i16 = b16 * barN, i24 = b24 * barN, iBrake = (b31 + 0.75) * barN, iEnd = (b31 + 1) * barN;
        // …and again as Prutti revs the machine over the butters: +2.5% across bars 72-75,
        // back to speed on the drop at 76
        const b72 = composed.indexOf(72), b76 = composed.indexOf(76), j72 = b72 * barN, j76 = b76 * barN;
        const rate0 = (p) => p < i16 ? 1 : p < i24 ? 1 + 0.03 * (0.5 - 0.5 * Math.cos(Math.PI * (p - i16) / (i24 - i16))) : p < iBrake ? 1.03 : p < iEnd ? 1 + 0.03 * (1 - (p - iBrake) / (iEnd - iBrake)) : 1;
        const rate = (p) => b72 > 0 && p >= j72 && p < j76 ? 1 + 0.025 * ((p - j72) / (j76 - j72)) ** 1.5 : rate0(p);
        let p = 0;
        for (let i = 0; i < n; i++) {
          const i0 = Math.floor(p), f = p - i0;
          for (const c of [0, 1]) st[2 * i + c] = i0 + 1 < n ? src[2 * i0 + c] * (1 - f) + src[2 * (i0 + 1) + c] * f : 0;
          p += rate(p);
        }
        console.log(`rpm: +3% from bar 16 into chorus 1, braking at the break (${((p - n) / SR).toFixed(2)} s shorter)`);
      }
    }
    // THE CHAMBER (@jeffrey 2026-12-04: "humanize everything, make it feel like the voices are
    // in a natural room … like a live set … instruments and vocals like a big chamber music
    // space, consistent space in the final mix"). The whole mix, band and voices together,
    // goes into one hall after everything else: early reflections off near walls (a handful
    // of taps, each side its own, the far side later and duller), then a ~2 s chamber tail
    // 22 ms behind, its send high-passed at 220 Hz so the low end stays dry and its top
    // damped like air. One room for everyone, the same from the first bar to the last
    if (!process.argv.includes("--no-chamber")) {
      const n = st.length >> 1, sendL = new Float32Array(n), sendR = new Float32Array(n);
      const hp = 1 - Math.exp(-2 * Math.PI * 220 / SR);
      let lL = 0, lR = 0;
      for (let i = 0; i < n; i++) { lL += hp * (st[2 * i] - lL); lR += hp * (st[2 * i + 1] - lR); sendL[i] = st[2 * i] - lL; sendR[i] = st[2 * i + 1] - lR; }
      const ER = [[0.011, 0.5, 0.017, 0.42], [0.019, 0.36, 0.026, 0.33], [0.031, 0.27, 0.037, 0.24], [0.047, 0.19, 0.053, 0.17]];
      const pre = Math.round(0.022 * SR);
      // A BEDROOM FIRST (@jeffrey 2026-12-05: "i wish the first piano notes have little reverb
      // and felt like we were really just in a bedroom piano"): the hall is all but shut for
      // the first four bars — only the near walls answer — and opens over the next four
      const hallIn = (send) => { if (!POP) return send; const z = new Float32Array(n), a = 4 * BAR * SR, b = 8 * BAR * SR; for (let i = 0; i < n; i++) z[i] = send[i] * (i < a ? 0.08 : i < b ? 0.08 + 0.92 * ((i - a) / (b - a)) ** 2 : 1); return z; };
      const tailL = hall(hallIn(sendL), { room: 0.86, damp: 0.42, tail: 0, spread: 0 }), tailR = hall(hallIn(sendR), { room: 0.86, damp: 0.42, tail: 0, spread: 23 });
      const rms = (y) => { let a = 0; for (let i = 0; i < y.length; i += 7) a += y[i] * y[i]; return Math.sqrt(a / (y.length / 7)); };
      const dryR = rms(sendL) + rms(sendR), wetR = rms(tailL) + rms(tailR), wk = (POP ? 0.15 : 0.2) * dryR / Math.max(1e-9, wetR);   // POP: a quarter less of the hall, for edges   // more of the dry (@jeffrey: "the overall envelopes need more of the dry mixed in")
      for (let i = n - 1; i >= 0; i--) {
        let eL = 0, eR = 0;
        for (const [dl, gl, dr, gr] of ER) {
          const a = i - Math.round(dl * SR), b = i - Math.round(dr * SR);
          if (a >= 0) { eL += gl * sendL[a]; eR += 0.6 * gl * sendL[a]; }
          if (b >= 0) { eR += gr * sendR[b]; eL += 0.6 * gr * sendR[b]; }
        }
        const j = i - pre;
        st[2 * i] += 0.1 * eL + (j >= 0 ? wk * tailL[j] : 0);
        st[2 * i + 1] += 0.1 * eR + (j >= 0 ? wk * tailR[j] : 0);
      }
      console.log("chamber: one hall for the whole mix (early reflections + ~2 s tail)");
    }
    // PRESSED TO VINYL (@jeffrey 2026-12-04: "let's bake it to a material … for our final pop
    // … vinyl!"): pop/lib/material.mjs `vinyl` — mono lows, lacquer, the off-centre swing,
    // the inner groove's lost top, and the surface — last, before the master's limiter
    // --material NAME picks any pop/lib/material.mjs material (cd, vinyl, vinyl-sharp, tape) or
    // none (@jeffrey 2026-12-07: "make a batch of no material and different materials … so i can decide")
    const MAT_ARG = process.argv.includes("--material") ? process.argv[process.argv.indexOf("--material") + 1] : null;
    if (!process.argv.includes("--no-vinyl") && MAT_ARG !== "none") {
      const { applyMaterial } = await import("../../lib/material.mjs");
      // …then a CD instead (@jeffrey 2026-12-04: "switch material from vinyl to CD, so it
      // feels more 90s"); --vinyl brings the record back
      const mat = MAT_ARG || (process.argv.includes("--vinyl") ? "vinyl-sharp" : "cd");
      applyMaterial(st, SR, mat);
      console.log(`material: ${mat}`);
    }
    // SHARPEN (@jeffrey 2026-12-04: "sharpen the whole master, it feels a little dull and not
    // crisp"): presence +1.5 dB at 3.2 kHz, a shelf +2.5 dB from 8 kHz, and a little
    // exciter — the top octave's own harmonics, from a high-passed copy gently saturated
    if (!process.argv.includes("--no-sharpen")) {
      const bq = (type, f, db, q = 0.8) => {
        const A = 10 ** (db / 40), w = 2 * Math.PI * f / SR, c = Math.cos(w), al = Math.sin(w) / (2 * q);
        let b0, b1, b2, a0, a1, a2;
        if (type === "peak") { b0 = 1 + al * A; b1 = -2 * c; b2 = 1 - al * A; a0 = 1 + al / A; a1 = -2 * c; a2 = 1 - al / A; }
        else { const s2 = 2 * Math.sqrt(A) * al; b0 = A * ((A + 1) + (A - 1) * c + s2); b1 = -2 * A * ((A - 1) + (A + 1) * c); b2 = A * ((A + 1) + (A - 1) * c - s2); a0 = (A + 1) - (A - 1) * c + s2; a1 = 2 * ((A - 1) - (A + 1) * c); a2 = (A + 1) - (A - 1) * c - s2; }
        return [b0 / a0, b1 / a0, b2 / a0, a1 / a0, a2 / a0];
      };
      const run = ([b0, b1, b2, a1, a2], ch) => { let x1 = 0, x2 = 0, y1 = 0, y2 = 0; for (let i = ch; i < st.length; i += 2) { const x = st[i], y = b0 * x + b1 * x1 + b2 * x2 - a1 * y1 - a2 * y2; x2 = x1; x1 = x; y2 = y1; y1 = y; st[i] = y; } };
      for (const ch of [0, 1]) {
        run(bq("peak", 3200, POP ? 2.5 : 1.5, 0.9), ch); run(bq("shelf", 8000, POP ? 3 : 2.5, 0.7), ch);   // POP: the pop references carry 4-6 dB more at 1.2-6 kHz
        const k = 1 - Math.exp(-2 * Math.PI * 6000 / SR); let lp = 0, l2 = 0;
        for (let i = ch; i < st.length; i += 2) { lp += k * (st[i] - lp); const hi = st[i] - lp; const ex = Math.tanh(4 * hi) / 4; l2 += k * (ex - l2); st[i] += 0.5 * (ex - l2); }
      }
      console.log("sharpen: presence, air shelf, exciter");
    }
    // LAPTOP BASS (@jeffrey 2026-12-04: "maybe could use some more bassy feel on the laptop
    // speakers, in the final mix"): a laptop can't move air under ~150 Hz, so the low end
    // is made heard as its harmonics — the 40-120 Hz band rectified and saturated, its
    // 2nd-4th harmonics (80-480 Hz) band-passed and added back, the ear filling in the
    // fundamental — and a little body at 120 Hz
    if (!process.argv.includes("--no-laptop-bass")) {
      const k1 = 1 - Math.exp(-2 * Math.PI * 120 / SR), k0 = 1 - Math.exp(-2 * Math.PI * 40 / SR), kh = 1 - Math.exp(-2 * Math.PI * 70 / SR), kl = 1 - Math.exp(-2 * Math.PI * 500 / SR);
      for (const ch of [0, 1]) {
        let a = 0, b = 0, h = 0, l = 0, body = 0, env = 0;
        for (let i = ch; i < st.length; i += 2) {
          const x = st[i]; a += k1 * (x - a); b += k0 * (a - b);
          const band = a - b; env = Math.max(Math.abs(band), env * 0.9995);
          const harm = Math.tanh(3 * Math.abs(band) / Math.max(0.02, env)) * env;
          h += kh * (harm - h); l += kl * ((harm - h) - l);
          body += (1 - Math.exp(-2 * Math.PI * 160 / SR)) * (x - body);
          st[i] = x + 0.9 * l + 0.12 * (body - a);
        }
      }
      console.log("laptop bass: low-end harmonics + body");
    }
    // UNMUD (@jeffrey 2026-12-05: "lets check for things being maxed out / turned to mud"):
    // measured, the hottest seconds were 70-88% low-mid or low end at a 6.4 dB crest. Two
    // bands ride themselves down only when they pile up — 260 Hz (the mud) by up to 6 dB,
    // 75 Hz (kick, sub and bass together) by up to 4 — and are left alone the rest of the time
    if (POP && !process.argv.includes("--no-unmud")) {
      const n = st.length >> 1;
      for (const [fc, q, pct, maxDb] of [[260, 0.8, 0.8, 6], [75, 0.7, 0.8, 4]]) {
        const w = 2 * Math.PI * fc / SR, al = Math.sin(w) / (2 * q), a0 = 1 + al, b0 = al / a0, a1 = -2 * Math.cos(w) / a0, a2 = (1 - al) / a0;
        const band = new Float32Array(2 * n), env = new Float32Array(n);
        for (const c of [0, 1]) { let x1 = 0, x2 = 0, y1 = 0, y2 = 0; for (let i = 0; i < n; i++) { const x = st[2 * i + c], y = b0 * x - b0 * x2 - a1 * y1 - a2 * y2; x2 = x1; x1 = x; y2 = y1; y1 = y; band[2 * i + c] = y; } }
        const ka = 1 - Math.exp(-1 / (0.01 * SR)), kr = 1 - Math.exp(-1 / (0.14 * SR));
        let e = 0; const samp = [];
        for (let i = 0; i < n; i++) { const p = band[2 * i] ** 2 + band[2 * i + 1] ** 2; e += (p > e ? ka : kr) * (p - e); env[i] = e; if (i % 480 === 0 && e > 1e-7) samp.push(e); }
        samp.sort((a, b) => a - b);
        const thr = samp[Math.floor(samp.length * pct)] || 1; let most = 0, on = 0;
        for (let i = 0; i < n; i++) {
          if (env[i] <= thr) continue;
          const cut = Math.min(maxDb, (2 / 3) * 10 * Math.log10(env[i] / thr)), k = 1 - 10 ** (-cut / 20);
          st[2 * i] -= k * band[2 * i]; st[2 * i + 1] -= k * band[2 * i + 1]; most = Math.max(most, cut); on++;
        }
        console.log(`unmud: ${fc} Hz eased ${(100 * on / n).toFixed(0)}% of the time, ${most.toFixed(1)} dB at most`);
      }
    }
    // THE AIR STAYS (@jeffrey 2026-12-06: "in the starting samples i hear some of the 'air'
    // die out … make sure the first 10 seconds has perfect noise profile"): every sample of
    // the opening brings its own hiss and takes it away when it ends. samples/air/intro-air.f32
    // (bin/intro-air.py) is steady noise with the spectrum of that opening's own quiet floor;
    // it lies under the first 10.5 s and is gone by 13 s, when the band is the air
    { const airF = resolve(HERE, "../samples/air/intro-air.f32");
      if (REVEAL && existsSync(airF) && !process.argv.includes("--no-air-bed")) {
        const ab = readFileSync(airF), air = new Float32Array(ab.buffer, ab.byteOffset, ab.length >> 2);
        const hold = 10.5 * SR, gone = 13 * SR, n = Math.min(air.length >> 1, st.length >> 1, gone);
        // (@jeffrey 2026-12-06: "can the noise profile fade in / room noise too, in first few
        // bars"): it comes up over the first two bars, not in 20 ms; --air-at-once for the old
        const fin = process.argv.includes("--air-at-once") ? 0.02 * SR : 2 * BAR * SR;
        for (let i = 0; i < n; i++) { const g = (i < fin ? 0.5 - 0.5 * Math.cos(Math.PI * i / fin) : 1) * (i < hold ? 1 : 0.5 + 0.5 * Math.cos(Math.PI * (i - hold) / (gone - hold))); st[2 * i] += g * air[2 * i]; st[2 * i + 1] += g * air[2 * i + 1]; }
        console.log(`air: a steady floor under the first 10 seconds, coming up over the first ${(fin / SR).toFixed(1)} s`);
      } }
    writeFileSync(`${WORK}/.hitbaker.f32`, buf);
    console.log("weeplace space: width plan applied");
  }
} else {
for (let i = 0; i < fadeN; i++) { const g = i / fadeN; L[NT - 1 - i] *= g; R[NT - 1 - i] *= g; }
const mags = [];
for (let i = 0; i < NT; i += 4) { const a = Math.abs(L[i]); if (a > 1e-4) mags.push(a); }
mags.sort((a, b) => a - b);
const p999 = mags[Math.floor(mags.length * 0.999)] || 1;
const scale = 0.85 / p999;
for (let i = 0; i < NT; i++) { L[i] *= scale; R[i] *= scale; }
const st = new Float32Array(NT * 2);
for (let i = 0; i < NT; i++) { st[2 * i] = L[i]; st[2 * i + 1] = R[i]; }
writeFileSync(`${WORK}/.hitbaker.f32`, Buffer.from(st.buffer));
}
const premasterArgs = ["-hide_banner", "-loglevel", "error", "-y", "-f", "f32le", "-ar", String(SR), "-ac", "2",
  "-i", `${WORK}/.hitbaker.f32`];
if (TONE) {
  // Mix the oscillator after the bar edits so its phase runs through every join.
  premasterArgs.push("-i", `${WORK}/carrier.wav`, "-filter_complex",
    "[1:a]pan=stereo|c0=c0|c1=c0[center];[0:a][center]amix=inputs=2:duration=first:normalize=0[mix]", "-map", "[mix]");
}
const print = sh("ffmpeg", [...premasterArgs, "-c:a", "pcm_f32le", `${WORK}/hitbaker-premaster.wav`]);
if (print.status !== 0) throw new Error("could not print the premaster");

// ── master: the cut-wax material chain, retuned for the chart print:
// wider highs, more excitement, 16.5k ceiling, TARGET −8.5 ────────────
// reveal: −9 (@jeffrey 2026-12-04: "the overall volume" — the loud edge of the house law)
const TARGET = process.argv.includes("--target") ? Number(process.argv[process.argv.indexOf("--target") + 1])   // --target -12: the streaming print (Spotify plays everything at -14; see release/distrokid/UPLOAD.md)
  : POP ? -9.5 : REVEAL ? -10.0 : BACH ? -10.0 : LEAN ? -11.0 : -10.0;   // house master law: −10 ±1 LUFS, ≤ −2 dBTP
// --bach: the record retuned so C is 528 Hz (C5 523.25 → 528, +14.6 cents;
// the tempo rides up with it, 124 → 125.1)
const MATERIAL = (BACH ? `asetrate=${Math.round(SR * 528 / (440 * 2 ** (3 / 12)))},aresample=${SR},` : "") +
  `acrossover=split=${REVEAL ? 180 : 120}:order=4th[low][high];` +
  "[low]pan=stereo|c0=0.5*c0+0.5*c1|c1=0.5*c0+0.5*c1[lowm];" +
  `[high]stereotools=slev=${REVEAL ? 1.0 : 1.15},aexciter=amount=2.2:drive=7:blend=0:freq=5500[hip];` +
  "[lowm][hip]amix=inputs=2:normalize=0," +
  (REVEAL ? "" : "volume=1.1dB,asoftclip=type=tanh,volume=-0.8dB,") +
  (POP ? "acompressor=threshold=0.4:ratio=1.8:attack=20:release=160:makeup=1.2:knee=8,"   // pop: held together a little harder
    : REVEAL ? "acompressor=threshold=0.5:ratio=1.4:attack=30:release=200:makeup=1.1:knee=8,"   // club: the transients through
    : BACH ? "acompressor=threshold=0.35:ratio=2:attack=15:release=200:makeup=1.3:knee=6,"   // pop glue
    : LEAN ? "acompressor=threshold=0.5:ratio=1.4:attack=20:release=220:makeup=1.2:knee=8,"
    : "acompressor=threshold=0.30:ratio=1.9:attack=8:release=180:makeup=1.4:knee=8,") +
  "equalizer=f=400:t=q:w=1.4:g=-4," +
  "equalizer=f=150:t=q:w=1.0:g=-1.5," +
  "equalizer=f=2800:t=q:w=1.6:g=1.5," +
  "treble=g=3:f=7500," +
  // reveal: club bandwidth (@jeffrey 2026-12-04: "is it compressing it all? … open it up to a
  // more club style bandwidth, deep range"): the sub down to 20 Hz with a lift at 45 Hz, and
  // the top left open to 20 kHz instead of the chart print's 16.5k ceiling
  // POP: with the top and the words brought up the sub read 4 dB lower against the mix, so
  // the low shelf comes up with them
  (POP ? "bass=g=4.5:f=50:w=0.8,highpass=f=20,lowpass=f=20000" : REVEAL ? "bass=g=2.5:f=45:w=0.8,highpass=f=20,lowpass=f=20000" : "highpass=f=28,lowpass=f=16500");
sh("ffmpeg", ["-y", "-v", "error", "-i", `${WORK}/hitbaker-premaster.wav`,
  "-filter_complex", `[0:a]${MATERIAL}[out]`, "-map", "[out]",
  "-ar", String(SR), "-c:a", "pcm_f32le", `${WORK}/hitbaker-wax.wav`]);
// EXACTLY 125 (@jeffrey 2026-12-06, for DJs): the --bach retune (C = 528 Hz) carries the
// tempo up with the pitch, 124 → 125.127 BPM — a number no DJ types in. The waxed print is
// eased 0.1% slower with its pitch kept (rubberband's finer engine), so the record sits on
// 125.000 BPM to the sample and its tuning stays C = 528. --no-exact-bpm leaves 125.127.
if (BACH && !process.argv.includes("--no-exact-bpm")) {
  const was = 124 * Math.round(SR * 528 / (440 * 2 ** (3 / 12))) / SR, waxT = `${WORK}/hitbaker-wax-125.wav`;
  if (sh("rubberband", ["-q", "-3", "-T", String(125 / was), `${WORK}/hitbaker-wax.wav`, waxT]).status !== 0) throw new Error("rubberband could not set the tempo");
  sh("ffmpeg", ["-y", "-v", "error", "-i", waxT, "-ar", String(SR), "-c:a", "pcm_f32le", `${WORK}/hitbaker-wax.wav`]);
  console.log(`tempo: ${was.toFixed(3)} → 125.000 BPM (pitch kept)`);
}

const measure = (file) => {
  const r = spawnSync("ffmpeg", ["-hide_banner", "-nostats", "-i", file,
    "-af", "ebur128=peak=true", "-f", "null", "-"], { encoding: "utf8", maxBuffer: 64 * 1024 * 1024 });
  const text = r.stderr || "";
  const I = [...text.matchAll(/I:\s+(-?[\d.]+) LUFS/g)].pop()?.[1];
  const P = [...text.matchAll(/Peak:\s+(-?[\d.]+) dBFS/g)].pop()?.[1];
  const LRA = [...text.matchAll(/LRA:\s+([\d.]+) LU\b/g)].pop()?.[1];
  return { I: Number(I), P: Number(P), LRA: Number(LRA) };
};
let gain = TARGET - measure(`${WORK}/hitbaker-wax.wav`).I;
let final = null;
for (let round = 0; round < 5; round++) {
  sh("ffmpeg", ["-y", "-v", "error", "-i", `${WORK}/hitbaker-wax.wav`,
    // POP: the peaks soft-clipped first (tanh, at 192 k so it doesn't alias), brought back to
    // 48 k so the band-limiting overshoot of the clipped tops is in front of the limiter, not
    // after it; then the limiter, at the house ceiling of −2 dBTP
    "-af", `volume=${gain.toFixed(2)}dB,aresample=192000,` + (POP
      ? "asoftclip=type=tanh:threshold=1,aresample=48000,aresample=192000,alimiter=limit=0.76:attack=5:release=90:level=disabled,aresample=48000"
      : "alimiter=limit=0.74:attack=5:release=90:level=disabled,aresample=48000"),
    "-ar", String(SR), "-c:a", "pcm_s24le", `${WORK}/hitbaker-master.wav`]);
  final = measure(`${WORK}/hitbaker-master.wav`);
  console.log(`master round ${round}: static ${gain.toFixed(2)} dB → I ${final.I} LUFS · LRA ${final.LRA} · TP ${final.P} dBFS`);
  if (Math.abs(final.I - TARGET) <= 0.35) break;
  gain += Math.max(-3, Math.min(3, TARGET - final.I)) * 0.9;
}

// LESS DEAD TIME (@jeffrey 2026-12-04: "the ending needs less dead time too please, after
// the whistlegraph dot org stamp"): the record ends 1.2 s after the last sound over −40 dBFS
// (the stamp's last echo), faded over the last 0.8 s
if (REVEAL) {
  const pcm = spawnSync("ffmpeg", ["-v", "error", "-i", `${WORK}/hitbaker-master.wav`, "-f", "f32le", "-ac", "1", "-ar", String(SR), "pipe:1"], { maxBuffer: 1 << 30 }).stdout;
  const y = new Float32Array(pcm.buffer, pcm.byteOffset, pcm.length >> 2), w = Math.round(0.05 * SR);
  let last = 0;
  for (let i = 0; i + w <= y.length; i += w) { let a = 0; for (let j = i; j < i + w; j++) a += y[j] * y[j]; if (Math.sqrt(a / w) > 0.01) last = i + w; }
  const end = Math.min(y.length / SR, last / SR + 1.2);
  sh("ffmpeg", ["-v", "error", "-y", "-i", `${WORK}/hitbaker-master.wav`, "-af", `atrim=0:${end.toFixed(3)},afade=t=out:st=${(end - 0.8).toFixed(3)}:d=0.8`, "-c:a", "pcm_s24le", `${WORK}/hitbaker-master-trim.wav`]);
  sh("mv", [`${WORK}/hitbaker-master-trim.wav`, `${WORK}/hitbaker-master.wav`]);
  console.log(`ending: trimmed to ${end.toFixed(2)} s (${(y.length / SR - end).toFixed(2)} s of tail cut)`);
}
for (const [ext, args] of [["wav", ["-c:a", STORY ? "pcm_s24le" : "pcm_s16le"]],
  ["mp3", ["-c:a", "libmp3lame", "-q:a", "2"]]])
  sh("ffmpeg", ["-hide_banner", "-loglevel", "error", "-y", "-i", `${WORK}/hitbaker-master.wav`,
    "-metadata", `title=${NAME}`, "-metadata", "artist=Whistlegraph Dot Org",
    ...args, `${OUT}/${NAME}.${ext}`]);
console.log(`✓ ${OUT}/${NAME}.wav + .mp3 — I ${final.I} LUFS · LRA ${final.LRA} LU · TP ${final.P} dBFS`);
console.log(`  verify: pop/.venv/bin/python pop/study/study.py pop/imab/out/imab-hitbaker-demo1.wav --out pop/study/out/imab-hitbaker --title "imab hitbaker" --artist "Whistlegraph Dot Org"`);
