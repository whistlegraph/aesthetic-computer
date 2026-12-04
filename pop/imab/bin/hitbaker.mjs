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

import { readFileSync, writeFileSync, existsSync, mkdirSync, readdirSync, statSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { spawnSync } from "node:child_process";
import { mixEventMarimba } from "../../marimba/synths/marimba.mjs";
import { applyWobble } from "../../dance/synths/fx.mjs";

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
const CLOSURE_AIR = process.argv.includes("--closure-air");
const CLOSURE_GATE = CLOSURE_AIR || process.argv.includes("--closure-gate");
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
const WORK = resolve(process.env.HOME, ".cache/ac/imab", CLOSURE_AIR ? "word-comp-air" : CLOSURE_GATE ? "word-comp-gate" : WORD_COMP ? "word-comp" : PAIRED ? "paired" : CLASSIC_TONE ? "oldvox-tone" : CLEAN ? "tone-clean" : TONE ? "tone" : FLOW ? "flow" : LOOP ? "loop" : PRISM ? "prism" : POCKET ? "pocket" : STORY ? "story" : ".");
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
const vocalPickup = TONE && !CLASSIC_TONE ? 0.28 : 0;
const LOOP_PASSES = [[0, 0.58], [8, 0.72], [24, 0.96], [32, 1], [40, 0.78], [56, 1], [72, 0.84], [88, 1.08]];
const LOOP_BARS = [];
for (const [start] of LOOP_PASSES) {
  const previous = LOOP_BARS.at(-1);
  if (previous && previous[1] === start) previous[1] = start + 8;
  else LOOP_BARS.push([start, start + 8]);
}
LOOP_BARS.at(-1)[1] += 2; // Let the band's cadence ring after the last "room".
if (STORY && JS) throw new Error("--story requires the C engine for its bar edits");
const RELEASE_BARS = LOOP ? LOOP_BARS : STORY ? STORY_BARS : TWO ? [[0, 9], [21, 44], [52, 56], [72, 88], [92, 98]] : [[0, 16], [20, 48], [52, 84], [88, 98]];
const NAME = process.env.IMAB_NAME || (CLOSURE_AIR ? "imab-hitbaker-word-comp-air" : CLOSURE_GATE ? "imab-hitbaker-word-comp-gate" : WORD_COMP ? "imab-hitbaker-word-comp" : PAIRED ? "imab-hitbaker-paired" : CLASSIC_TONE ? "imab-hitbaker-oldvox-tone" : CLEAN ? "imab-hitbaker-tone-clean" : TONE ? "imab-hitbaker-tone" : FLOW ? "imab-hitbaker-flow" : LOOP ? "imab-hitbaker-loop" : PRISM ? "imab-hitbaker-prism" : POCKET ? "imab-hitbaker-pocket" : STORY ? "imab-hitbaker-story" : TWO ? "imab-hitbaker-release2min" : RELEASE ? "imab-hitbaker-release1" : BACH ? "imab-hitbaker-bach8" : OLDVOX ? "imab-hitbaker-oldvox1" : PLAIN ? "imab-hitbaker-plain1" : LEAN ? "imab-hitbaker-angel1" : "imab-hitbaker-demo1");
const BARS = LEAN ? 98 : 100, TAIL = LEAN ? 2.4 : 2.5;
const NT = Math.ceil((BARS * BAR + TAIL) * SR);
const T = (b) => b * BAR;

const f32Cache = new Map();
const readF32 = (wav) => {
  if (f32Cache.has(wav)) return f32Cache.get(wav);
  const y = readF32Raw(wav);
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
const put = (buf, y, t, g) => {
  if (!JS) { if (y && y.length) SCORE.push(`put ${busName.get(buf)} ${smp(y)} ${t} ${g}`); return; }
  const a = Math.floor(t * SR); if (a < 0 || a >= NT) return;
  const z = Math.min(NT, a + y.length);
  for (let j = 0; a + j < z; j++) buf[a + j] += y[j] * g;
};
// a placed sample with fades: in over fadeIn samples, out over the last
// fadeOut samples before lim (0 = no fade); plays min(length, lim) samples
const putf = (buf, y, t, g, fadeIn, lim, fadeOut) => {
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
const QUIET = (part, bar) => BACH && bar < (QUIET_UNTIL[part] ?? 0);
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
if (!JS) { for (let b = 0; b < BARS * 4; b++) if (!inBreak(Math.floor(b / 4)) && !QUIET("kick", Math.floor(b / 4))) SCORE.push(`duck ${b * BEAT} ${DUCK_DEPTH} ${DUCK_TAU}`); }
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
for (let bar = 0; bar < 96; bar++) {
  if (BACH || inBreak(bar)) continue;                   // --bach: the drummer below plays the backbeat
  const fin = SEC(bar) === "finale";
  for (const beat of [1, 3]) {
    const t = T(bar) + beat * BEAT;
    put(backBuf, S.snare, t + eager(), 3.6);
    put(backBuf, NSNARE, t + eager(), 1.6);
    put(backBuf, CLAP, t + 0.004 + eager(), 2.8);
    if (fin) put(backBuf, CLAP2, t + 0.009 + eager(), 1.8);
  }
}
if (!POCKET) { // the roll into the finale door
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
const bassBuf = BUS("bass");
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
  for (let bar = 2; bar < 96; bar++) {
    if (inBreak(bar)) continue;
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
  const SNARE = kit(RK, ["rock-snare-v2-01", "rock-snare-v2-02", "rock-snare-v2-03", "rock-snare-v2-04"]);
  const GHOST = kit(RK, ["rock-snare-ghost-01", "rock-snare-ghost-02", "rock-snare-ghost-03"]);
  const STICK = kit(RK, ["rock-snare-sidestick-01", "rock-snare-sidestick-02"]);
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
        const drum = sparse || bar < 24 || verse ? STICK : SNARE;
        if (drum.length) putf(backBuf, pick(drum, bar % 2, 2), on(bar, 2),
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
  for (const door of [8, 24, 40, 56, 76]) if (!POCKET && CRASH.length) put(crashBuf, CRASH[door % CRASH.length], T(door) + 0.004, 0.5);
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
  subject(0, "subject", 84, "glockenspiel", 0.5);
  if (!STORY) subject(2, "answer", 72, "vibraphone_off", 0.55, 0.6);
  subject(4, "subject", 72, "kalimba", 0.7);
  subject(4, "inverse", 84, "glockenspiel", 0.35);
  // chorus 2: the counter-subject — the hook inverted, two beats behind the voice
  for (const b of (STORY ? [64] : [56, 60, 64, 68])) subject(b + 0.5, "inverse", 72, "vibraphone_off", 0.4, 0.6);
  // the break: alone over the G pedal, the subject inverted around G
  subject(72, "inverse-answer", 72, "glockenspiel", 0.55);
  // the finale is a stretto: each entry starts before the last has finished
  for (const b of (POCKET ? [84] : [76, 80, 84, 88])) {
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
const keysBuf = BUS("keys");
if (BACH) {
  const play = (t, m, beats, vel) => put(keysBuf, pianoNote(m, beats), t, 0.32 * vel ** 1.6);
  const PCS = { C: [0, 4, 7], F: [5, 9, 0], G: [7, 11, 2], Am: [9, 0, 4], Dm: [2, 5, 9] };
  const pc = (m) => ((m % 12) + 12) % 12;
  const isTone = (m, ch) => PCS[ch].includes(pc(m));
  const stepD = (m, d) => { let x = m + d; while (!DIAT.includes(pc(x))) x += d; return x; };
  const toneNear = (m, ch, d = 1) => { let x = m; while (!isTone(x, ch)) x += d; return x; };
  const S16 = BEAT / 4;
  for (let bar = 4; bar < 96; bar++) {
    if (inBreak(bar)) continue;
    const ch = chord(bar), phrase = bar % 8, sec = SEC(bar), verse = sec.startsWith("verse");
    const t0 = T(bar), loud = verse ? 0.7 : sec === "finale" ? 1 : 0.85;
    // LEFT HAND
    const root = toneNear(48, ch), third = toneNear(root + 3, ch), fifth = toneNear(root + 6, ch);
    if (POCKET) {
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
    const duration = 8 * BAR - (CLASSIC_TONE ? 0.005 : 0.45);
    const stretchArgs = ["-q", "-3", "-D", duration.toFixed(6)];
    if (CLASSIC_TONE) {
      const result = sh(PY, [resolve(HERE, "oldvox_timing.py"), performance,
        resolve(OUT, "imab-set-7427025009693986079-targets.fitted.json"),
        resolve(OUT, "imab-sacredvox.lyrics.json"), WORK, String(duration), ...(PAIRED ? ["--paired"] : []),
        ...(WORD_COMP ? ["--word-comp"] : [])]);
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
  }
  const result = sh(PY, choirArgs);
  if (result.status !== 0) throw new Error("could not render the Whistlegraph unison");
  const choir = readF32(choirFile);
  if (LOOP) {
    if (choir.length > Math.floor((8 * BAR - vocalPickup) * SR)) throw new Error("vocal exceeds its eight-bar pass");
    for (const [bar, gain] of LOOP_PASSES) {
      putf(voxStem, choir, T(bar) + vocalPickup, gain, Math.round(0.005 * SR), choir.length, Math.round(0.025 * SR));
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
const addPlaced = (src, deg = 0, depth = 0, gain = 1, perSample = null, sideAmt = 0) => {
  if (TONE) gain *= toneBand[busName.get(src)] ?? 1;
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
if (BACH) addPlaced(keysBuf, -12, 0.12, 1, pumpVox, 0.45);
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
if (STORY) SCORE.push("stage storyLead 0.5");
if (haveVox && !JS) SCORE.push(`voice ${PLAIN || BACH ? 1 : 0} ${VLEAN ? 1 : 0} ${TONE ? "storyLead|-" : STORY ? "storyLead|pumplight" : BACH ? "pumplight" : "-"} ${BACH ? 32 : PLAIN ? 20 : 10}`);
if (haveVox && JS) {
  const rms = (a) => { let s = 0, n = 0; for (let i = 0; i < a.length; i++) if (Math.abs(a[i]) > 1e-4) { s += a[i] * a[i]; n++; } return Math.sqrt(s / Math.max(1, n)); };
  const inst = new Float32Array(NT);
  for (let i = 0; i < NT; i++) inst[i] = (L[i] + R[i]) / 2;
  const ri = rms(inst);
  const vg = Math.min(BACH ? 32 : PLAIN ? 20 : 10, (ri * (PLAIN || BACH ? 4.4 : 3.2)) / Math.max(1e-9, rms(voxStem)));   // PLAIN: the voice in front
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
  const TRIM = (b) => b < 4 ? (PLAIN || OLDVOX ? -4 : -8) : b < 8 ? (PLAIN || OLDVOX ? -3.5 : -6) : b < 20 ? -3.5 : b < 24 ? -2 : b < 40 ? 0
    : b < 52 ? -3 : b < 56 ? -1.5 : b < 72 ? 0 : b < 76 ? -3.5 : b < 96 ? 0.8 : -2.5;
  if (!JS) SCORE.push(`trim ${Array.from({ length: BARS }, (_, b) => TRIM(b)).join(" ")}`);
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
  if (RELEASE) SCORE.push(`edit ${RELEASE_BARS.flat().join(" ")}`);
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
const TARGET = BACH ? -10.0 : LEAN ? -11.0 : -10.0;   // house master law: −10 ±1 LUFS, ≤ −2 dBTP
// --bach: the record retuned so C is 528 Hz (C5 523.25 → 528, +14.6 cents;
// the tempo rides up with it, 124 → 125.1)
const MATERIAL = (BACH ? `asetrate=${Math.round(SR * 528 / (440 * 2 ** (3 / 12)))},aresample=${SR},` : "") +
  "acrossover=split=120:order=4th[low][high];" +
  "[low]pan=stereo|c0=0.5*c0+0.5*c1|c1=0.5*c0+0.5*c1[lowm];" +
  "[high]stereotools=slev=1.15,aexciter=amount=2.2:drive=7:blend=0:freq=5500[hip];" +
  "[lowm][hip]amix=inputs=2:normalize=0," +
  "volume=1.1dB,asoftclip=type=tanh,volume=-0.8dB," +
  (BACH ? "acompressor=threshold=0.35:ratio=2:attack=15:release=200:makeup=1.3:knee=6,"   // pop glue
    : LEAN ? "acompressor=threshold=0.5:ratio=1.4:attack=20:release=220:makeup=1.2:knee=8,"
    : "acompressor=threshold=0.30:ratio=1.9:attack=8:release=180:makeup=1.4:knee=8,") +
  "equalizer=f=400:t=q:w=1.4:g=-4," +
  "equalizer=f=150:t=q:w=1.0:g=-1.5," +
  "equalizer=f=2800:t=q:w=1.6:g=1.5," +
  "treble=g=3:f=7500," +
  "highpass=f=28,lowpass=f=16500";
sh("ffmpeg", ["-y", "-v", "error", "-i", `${WORK}/hitbaker-premaster.wav`,
  "-filter_complex", `[0:a]${MATERIAL}[out]`, "-map", "[out]",
  "-ar", String(SR), "-c:a", "pcm_f32le", `${WORK}/hitbaker-wax.wav`]);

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
    "-af", `volume=${gain.toFixed(2)}dB,aresample=192000,` +
      "alimiter=limit=0.74:attack=5:release=90:level=disabled,aresample=48000",
    "-ar", String(SR), "-c:a", "pcm_s24le", `${WORK}/hitbaker-master.wav`]);
  final = measure(`${WORK}/hitbaker-master.wav`);
  console.log(`master round ${round}: static ${gain.toFixed(2)} dB → I ${final.I} LUFS · LRA ${final.LRA} · TP ${final.P} dBFS`);
  if (Math.abs(final.I - TARGET) <= 0.35) break;
  gain += Math.max(-3, Math.min(3, TARGET - final.I)) * 0.9;
}

for (const [ext, args] of [["wav", ["-c:a", STORY ? "pcm_s24le" : "pcm_s16le"]],
  ["mp3", ["-c:a", "libmp3lame", "-q:a", "2"]]])
  sh("ffmpeg", ["-hide_banner", "-loglevel", "error", "-y", "-i", `${WORK}/hitbaker-master.wav`,
    "-metadata", `title=${NAME}`, "-metadata", "artist=Whistlegraph Dot Org",
    ...args, `${OUT}/${NAME}.${ext}`]);
console.log(`✓ ${OUT}/${NAME}.wav + .mp3 — I ${final.I} LUFS · LRA ${final.LRA} LU · TP ${final.P} dBFS`);
console.log(`  verify: pop/.venv/bin/python pop/study/study.py pop/imab/out/imab-hitbaker-demo1.wav --out pop/study/out/imab-hitbaker --title "imab hitbaker" --artist "Whistlegraph Dot Org"`);
