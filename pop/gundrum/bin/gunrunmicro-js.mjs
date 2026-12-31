// The JS reference for the sample-for-sample check (GUNDRUM_ENGINE=js).
import { writeFileSync, mkdirSync, existsSync, readFileSync } from "node:fs";
import { resolve } from "node:path";
import { spawnSync, execFileSync } from "node:child_process";

export function render({
  base, stemDir, only, LANE, SR, N, BPM, STEP, BAR, BEAT, END, RELEASE, STORY, CAN_FIRST, KIT, SUB_LEVEL, DRIVE, TARGET,
  sidechain, VOX, frames, ending, events, movements, stage, lerp, name, dB, dynSteps, dynDb, midChords, shots, grenade, whole, lowpass, ROCK,
}) {
// ── the ear (@jeffrey 2026-11-22: "have the stereo mix be based on an ear") ──────────────────────────
// Every placed source is heard by two ears 17.5 cm apart instead of being panned by level. From the side
// (pan ±1 = 90°) the far ear hears it up to 0.66 ms later (Woodworth: a/c · (θ + sin θ)), about 3 dB
// quieter and darker (the head's shadow: a low-pass down to about 4 kHz); the near ear a little louder.
// In the middle both ears hear the same. earAt is a fixed source; earMoving takes a pan per sample.
const EAR_GAP = .0875 / 343;
function earAt(out, pan) {
  const th = Math.max(-1, Math.min(1, pan)) * Math.PI / 2, s = Math.abs(Math.sin(th));
  const d = Math.round(EAR_GAP * (Math.abs(th) + s) * SR), near = .707 * (1 + .12 * s), far = .707 * (1 - .3 * s);
  const a = 1 - Math.exp(-2 * Math.PI * (20000 / (1 + 4 * s)) / SR);
  const nearCh = pan >= 0 ? out.R : out.L, farCh = pan >= 0 ? out.L : out.R, n = nearCh.length;
  let lp = 0;
  return (k, v) => { if (k >= 0 && k < n) nearCh[k] += near * v; lp += a * (v - lp); const j = k + d; if (j >= 0 && j < n) farCh[j] += far * lp; };
}
function earMoving(out) {
  let lpL = 0, lpR = 0;
  const n = out.L.length, add = (ch, x, v) => { const j = Math.floor(x), f = x - j; if (j >= 0 && j + 1 < n) { ch[j] += v * (1 - f); ch[j + 1] += v * f; } };
  return (k, v, pan) => {
    const th = Math.max(-1, Math.min(1, pan)) * Math.PI / 2, s = Math.sin(th), as = Math.abs(s), itd = EAR_GAP * (Math.abs(th) + as) * SR;
    const shade = 1 - Math.exp(-2 * Math.PI * (20000 / (1 + 4 * as)) / SR), open = 1 - Math.exp(-2 * Math.PI * 20000 / SR);
    lpL += (s > 0 ? shade : open) * (v - lpL); lpR += (s < 0 ? shade : open) * (v - lpR);
    add(out.L, k + (s > 0 ? itd : 0), .707 * (1 + (s < 0 ? .12 : -.3) * as) * lpL);
    add(out.R, k + (s < 0 ? itd : 0), .707 * (1 + (s > 0 ? .12 : -.3) * as) * lpR);
  };
}
const bus = Object.fromEntries(Object.keys(KIT).map((k) => [k, { L: new Float32Array(N), R: new Float32Array(N) }]));
for (const [e, { y, lead, pan }] of shots) {
  if (!(e.voice in KIT)) continue;
  const b = bus[e.voice], i0 = Math.round(e.time * SR) - lead, ear = earAt(b, pan);
  for (let i = Math.max(0, -i0); i < y.length && i0 + i < N; i++) ear(i0 + i, y[i] * e.vel);
}

// ── the sub: a sine with a little second and third, and a quiet reese an
// octave up so it reads on small speakers. Mono, dry. ─────────────────
const subBus = new Float32Array(N), reese = new Float32Array(N);
for (const e of events.filter((e) => e.voice === "sub")) {
  const hz = 440 * 2 ** ((e.midi - 69) / 12), i0 = Math.round(e.time * SR), n = Math.round(e.len * STEP * SR);
  // attack: 8 ms on a raised-sine curve (no click); decay: down to 72 % over about 0.35 s; release: an
  // exponential tail of 70 ms from wherever the level is when the note ends (no straight-line cut)
  const rise = .008 * SR, fall = .07 * SR, lean = Math.min(1.25, (65 / hz) ** .35);   // the lowest notes a little hotter
  const shape = (i) => { const t = i / SR, on = i < rise ? .5 - .5 * Math.cos(Math.PI * i / rise) : 1; return on * (.72 + .28 * Math.exp(-t / .35)); };
  const atEnd = shape(n);
  for (let i = 0; i < n + 5 * fall && i0 + i < N; i++) {
    const t = i / SR, env = i < n ? shape(i) : atEnd * Math.exp(-(i - n) / fall);
    const p = 2 * Math.PI * hz * t;
    subBus[i0 + i] += e.vel * lean * env * Math.tanh(1.4 * (Math.sin(p) + .22 * Math.sin(2 * p) + .1 * Math.sin(3 * p)));
    if (STORY) subBus[i0 + i] += e.vel * env * (.13 * Math.sin(5 * p) + .08 * Math.sin(7 * p) + .04 * Math.sin(10 * p));
    const saw = (f) => 2 * ((f * t) % 1) - 1;
    reese[i0 + i] += e.vel * env * .5 * (saw(2 * hz * 1.007) + saw(2 * hz / 1.007));
  }
}
{ const growl = lowpass(reese, 420); for (let i = 0; i < N; i++) subBus[i] += .16 * growl[i]; }
// the kick pushes the sub (and, harder, the booms) out of its way
const kickDuck = (depth, tau) => {
  const d = new Float32Array(N).fill(1);
  for (const e of events.filter((e) => e.voice === "kick" && e.form === "drums")) {
    const i0 = Math.round(e.time * SR);
    for (let i = 0; i < 6 * tau * SR && i0 + i < N; i++) d[i0 + i] = Math.min(d[i0 + i], 1 - depth * Math.exp(-i / (tau * SR)) * Math.min(1, i / 96));
  }
  return d;
};
{ const duck = STORY ? kickDuck(.48, .08) : kickDuck(RELEASE ? .85 : .75, .06); for (let i = 0; i < N; i++) subBus[i] *= duck[i]; }
// the thump: the Barrett has the crack but not the chest, so every full stroke of the low drum gets a sine
// that falls from 135 to 46 Hz in a few ms and rings for a fifth of a second
for (const e of events.filter((e) => e.voice === "kick" && e.form === "drums")) {
  const i0 = Math.round(e.time * SR);
  for (let i = 0, ph = 0; i < .26 * SR && i0 + i < N; i++) {
    const t = i / SR; ph += 2 * Math.PI * (46 + 89 * Math.exp(-t / .028)) / SR;
    let tone = Math.sin(ph);
    if (STORY) tone += .085 * Math.sin(4 * ph) + .05 * Math.sin(6 * ph);
    subBus[i0 + i] += (STORY ? 1.36 : 1.5) * e.vel * Math.min(1, i / 40) * Math.exp(-t / .1) * tone;
  }
}

// no sampled bass here: the synthesized sub carries the line alone
const uprightBus = { L: new Float32Array(N), R: new Float32Array(N) };

// ── the high sines: pure, gliding, never clipped ──────────────────────
// Each line is one oscillator: notes that touch glide into each other.
// Each note has an attack, a decay to its sustain level and a release: the gate below is the shape the
// one-pole follower chases, so touching (legato) notes still re-articulate with a small bloom.
function sines(voice, { attack, release, glide, decay = .25, sustain = .6, bloom = 1, vibDepth = .05, vibOnset = .25 }) {
  const out = { L: new Float32Array(N), R: new Float32Array(N) }, lines = {};
  for (const e of events.filter((e) => e.voice === voice)) (lines[e.line] ??= []).push(e);
  Object.values(lines).forEach((notes, li) => {
    notes.sort((a, b) => a.time - b.time);
    const ons = notes.map((e) => Math.round(e.time * SR)), a0 = ons[0];
    const a1 = Math.min(N, ons.at(-1) + Math.round((notes.at(-1).len * STEP + 8 * release) * SR)), len = a1 - a0;
    const gA = new Float32Array(len), gM = new Float32Array(len);
    notes.forEach((e, k) => {
      const on = ons[k] - a0, gate = on + Math.round(e.len * STEP * .94 * SR), next = k + 1 < ons.length ? ons[k + 1] - a0 : len;
      const held = next - gate < .03 * SR ? next : Math.min(gate, next);   // touching notes are legato
      for (let i = on; i < next && i < len; i++) {
        gM[i] = e.midi;
        if (i < held) { const t = (i - on) / SR; gA[i] = e.vel * (sustain + (bloom - sustain) * Math.exp(-t / decay)); }
      }
    });
    const up = Math.exp(-1 / (attack * SR)), down = Math.exp(-1 / (release * SR)), slide = Math.exp(-1 / (glide * SR));
    const pan = voice === "pad" ? [-.55, .55, -.2, .25][li % 4] : stage("hi", notes[0].step, .3), ear = earAt(out, pan);
    let a = 0, m = gM[0], ph = 0, age = 0;
    for (let i = 0; i < len; i++) {
      a = gA[i] > a ? gA[i] + (a - gA[i]) * up : gA[i] + (a - gA[i]) * down;
      if (a < 1e-4) { m = gM[i]; age = 0; } else m = gM[i] + (m - gM[i]) * slide;
      age++;
      const vib = vibDepth * Math.min(1, Math.max(0, age / SR - vibOnset) / .4) * Math.sin(2 * Math.PI * 5.1 * age / SR);
      ph += 2 * Math.PI * 440 * 2 ** ((m + vib - 69) / 12) / SR;
      if (ph > 2 * Math.PI) ph -= 2 * Math.PI;
      const v = a * Math.sin(ph);
      ear(a0 + i, v);
    }
  });
  return out;
}
// the line, slippery (@jeffrey 2026-11-23: "more slippery / slidey … more like wiggly than blasted"):
// notes closer than 0.18 s are one phrase on one oscillator, so the pitch slides from note to note
// (portamento 45 ms, leaving 35 ms before the note so it lands on the beat) instead of each note being
// struck. Each phrase scoops up a semitone in 30 ms and falls five semitones as it lets go; a vibrato of ±0.3 st at eighth notes fades in 0.1 s
// into every held note. Attack 6 ms, a small
// bloom on each new note, release 0.15 s. Two saws a few cents apart and a square an octave down, through
// a resonant low-pass that pumps on every beat (widest on the one, where the line is also 18 % louder)
// instead of opening on each attack, and ducks 25 % under every kick.
function midSynth(list = events.filter((e) => e.voice === "mid"), { gate = 0, pan: panAt = null, gain = 1, out = { L: new Float32Array(N), R: new Float32Array(N) } } = {}) {
  const duck = new Float32Array(N).fill(1);                              // tucks under each kick, back in 0.12 s
  for (const k of events.filter((e) => e.voice === "kick")) {
    const i0 = Math.round(k.time * SR);
    if (sidechain) {
      const { ahead, depth } = sidechain, amount = Math.min(1, Math.max(0, k.vel)), on = i0 - ahead;
      for (let i = Math.max(0, -on); i < depth.length && on + i < N; i++)
        duck[on + i] = Math.min(duck[on + i], 1 - amount * depth[i]);
      continue;
    }
    for (let i = 0; i < .25 * SR && i0 + i < N; i++) if (i0 + i >= 0) duck[i0 + i] = Math.min(duck[i0 + i], 1 - .25 * Math.exp(-i / SR / .12));
  }
  const notes = list.slice().sort((a, b) => a.time - b.time), phrases = [];
  for (const e of notes) {
    const last = phrases.at(-1)?.at(-1);
    if (last && e.time - (last.time + Math.min(last.len * STEP, .6)) < .18) phrases.at(-1).push(e); else phrases.push([e]);
  }
  for (const ph of phrases) {
    const ons = ph.map((e) => Math.round(e.time * SR)), a0 = ons[0];
    const stop = ons.at(-1) - a0 + Math.round(Math.min(ph.at(-1).len * STEP, .6) * SR), len = stop + Math.round(.9 * SR);
    const gA = new Float32Array(len), gM = new Float32Array(len), gV = new Float32Array(len), gO = new Int32Array(len);
    ph.forEach((e, k) => {
      const on = ons[k] - a0, next = k + 1 < ph.length ? ons[k + 1] - a0 : stop;
      for (let i = on; i < next && i < len; i++) {
        const held = !gate || i - on < e.len * STEP * gate * SR;   // gate: stabs stop short, the pitch keeps sliding
        gV[i] = e.vel; gO[i] = on; gA[i] = held ? gain * e.vel * (.7 + .3 * Math.exp(-(i - on) / SR / .16)) : 0;
      }
      // the pitch leaves for each note 35 ms early, so the slide lands on the beat instead of behind it
      const lead = k ? Math.round(.035 * SR) : 0;
      for (let i = Math.max(0, on - lead); i < next - (k + 1 < ph.length ? Math.round(.035 * SR) : 0) && i < len; i++) gM[i] = e.midi;
    });
    for (let i = stop; i < len; i++) { gM[i] = gM[stop - 1]; gV[i] = gV[stop - 1]; gO[i] = gO[stop - 1]; }
    const avg = ph.reduce((t, e) => t + e.midi, 0) / ph.length;
    const pan = panAt ?? Math.max(-.95, Math.min(.95, stage("mid", ph[0].step, -.2) + (avg - 67) / 60)), ear = earAt(out, sidechain ? pan * .16 : pan);
    const up = Math.exp(-1 / (.006 * SR)), down = Math.exp(-1 / (.15 * SR)), slide = Math.exp(-1 / (.045 * SR)), scoop = Math.exp(-1 / (.03 * SR));
    for (let i = stop; i < len; i++) gM[i] = gM[stop - 1] - 5 * Math.min(1, (i - stop) / SR / .35);   // the phrase falls away
    let a = 0, m = gM[0] - 1, low = 0, band = 0, p1 = (a0 * .618) % 1, p2 = (a0 * .382) % 1, p3 = 0, vp = (a0 * .137) % 1;
    for (let i = 0; i < len && a0 + i < N; i++) {
      a = gA[i] > a ? gA[i] + (a - gA[i]) * up : gA[i] + (a - gA[i]) * down;
      m = gM[i] + (m - gM[i]) * (i < .06 * SR ? scoop : slide);
      const age = (i - gO[i]) / SR, t = i / SR;
      const beat = ((a0 + i) / SR) / (60 / BPM), inBeat = beat % 1, inBar = beat % 4;
      vp = (vp + BEAT * BPM / 60 / SR) % 1;                               // vibrato at the step
      const vib = .3 * Math.min(1, Math.max(0, age - .1) / .25) * Math.sin(2 * Math.PI * vp);
      const hz = 440 * 2 ** ((m + vib - 69) / 12);
      p1 = (p1 + hz * 1.004 / SR) % 1; p2 = (p2 + hz / 1.004 / SR) % 1; p3 = (p3 + hz / 2 / SR) % 1;
      const x = (2 * p1 - 1) + (2 * p2 - 1) + .6 * (p3 < .5 ? 1 : -1);
      const pump = Math.exp(-inBeat * 3.2), down1 = inBar < 1 ? 1 : 0;   // filter opens on every beat, most on the one
      const fc = Math.min(.45 * SR, 420 + hz * 1.4 + 600 * gV[i] + (500 + 500 * down1) * pump), f = 2 * Math.sin(Math.PI * fc / SR);
      const hp = x - low - .5 * band; band += f * hp; low += f * band;
      ear(a0 + i, a * (1 + .18 * down1 * pump) * duck[a0 + i] * Math.tanh(.6 * low));
    }
  }
  return out;
}
const midBus = midSynth();
for (const { notes, ...cfg } of midChords) midSynth(notes, { ...cfg, out: midBus });
// a voice with nothing to play shares one silent bus (most of the engine's layers are silent here, and each
// bus is two tracks the length of the song on a Mac with 8 GB)
let silent = null;
function clips(voice) {
const mine = events.filter((e) => e.voice === voice);
if (!mine.length) return (silent ??= { L: new Float32Array(N), R: new Float32Array(N) });
const donkeyBus = { L: new Float32Array(N), R: new Float32Array(N) };
for (const e of mine) {
  const { y, fade } = shots.get(e), i0 = Math.round(e.time * SR), n = y.length;
  if (e.to !== undefined) {                                   // a moving source: from e.pan to e.to across its length
    const ear = earMoving(donkeyBus);
    for (let i = 0; i < n && i0 + i < N; i++) ear(i0 + i, e.vel * y[i] * Math.min(1, (n - i) / fade), e.pan + (e.to - e.pan) * i / n);
  } else {
    const ear = earAt(donkeyBus, e.pan);
    for (let i = 0; i < n && i0 + i < N; i++) ear(i0 + i, e.vel * y[i] * Math.min(1, (n - i) / fade));
  }
}
return donkeyBus;
}
const rockBus = { L: new Float32Array(N), R: new Float32Array(N) }, rockWav = new Map();
const stereoWav = (name) => {
  const f = resolve(ROCK, `${name}.wav`);
  if (!existsSync(f)) return null;
  if (!rockWav.has(f)) {
    const raw = execFileSync("ffmpeg", ["-v", "error", "-i", f, "-ac", "2", "-ar", String(SR), "-f", "f32le", "-"], { maxBuffer: 1 << 28 });
    rockWav.set(f, new Float32Array(raw.buffer, raw.byteOffset, raw.byteLength >> 2).slice());
  }
  return rockWav.get(f);
};
// A glitch crash keeps its first 0.12 s, then the decay is read at a sliding rate: down a fifth over 1.6 s,
// with a wobble of ±70 cents that quickens from 5 to 11 Hz; every 70–130 ms a 25–60 ms slice may stick and
// repeat (once to three times), and now and then one jumps up a fourth. Seeded; both channels read alike.
const glitched = (y) => {
  let z = 172; const r = () => ((z = (z * 1664525 + 1013904223) >>> 0) / 2 ** 32);
  const n = y.length >> 1, out = [], keep = Math.round(.12 * SR);
  let pos = 0, i = 0, next = keep, repeat = 0, from = 0, len = 0, jump = 0;
  while (pos < n - 2 && out.length < 2 * 4 * SR) {
    const t = i / SR, after = Math.max(0, t - .12);
    if (i === next) {
      next = i + Math.round((.07 + .06 * r()) * SR);
      if (r() < .45) { repeat = 1 + Math.floor(3 * r()); len = Math.round((.025 + .035 * r()) * SR); from = pos; }
      jump = r() < .15 ? 5 : 0;
    }
    const semis = i < keep ? 0 : -7 * Math.min(1, after / 1.6) + .7 * Math.sin(2 * Math.PI * (5 * after + 1.5 * after * after)) + jump;
    const k = Math.floor(pos), f = pos - k;
    out.push(y[2 * k] * (1 - f) + y[2 * k + 2] * f, y[2 * k + 1] * (1 - f) + y[2 * k + 3] * f);
    pos += 2 ** (semis / 12);
    if (repeat && pos - from >= len) { pos = from; repeat--; }
    i++;
  }
  return Float32Array.from(out);
};
for (const e of events.filter((e) => e.voice === "rock")) {
  const i0 = Math.round(e.time * SR);
  for (let [y, g] of [[stereoWav(e.rock), 1], [e.room ? stereoWav(`${e.rock}-room`) : null, e.room]]) {
    if (!y) continue;
    if (e.glitch) y = glitched(y);
    for (let i = 0; 2 * i + 1 < y.length && i0 + i < N; i++) { rockBus.L[i0 + i] += e.vel * g * y[2 * i]; rockBus.R[i0 + i] += e.vel * g * y[2 * i + 1]; }
  }
}
// ── the keys: an electric piano, synthesized ──────────────────────────
// Each note is a sine whose phase is pushed by another sine at the same pitch (the tine and the bar it
// drives): pushed hard at the attack, more the harder the key is struck, and relaxing in a quarter of a
// second, so a hard note barks and then goes round. A quiet partial seven times up rings for 40 ms as the
// hammer leaves. Two copies a few cents apart sit left and right, and the whole instrument sways between
// the speakers 4.6 times a second. Then a 4.5 kHz low-pass and a slow chorus (13 ms ±3 ms at 0.6 Hz).
const keysBus = { L: new Float32Array(N), R: new Float32Array(N) };
// (2026-11-28, @jeffrey: "more exquisite grand piano… tones coming in".) The chords are now on the AC grand:
// the Salamander Grand Piano anchors in fedac/native/samples/piano (CC0, Alexander Holm), played as AC OS
// and Menu Band play them: the nearest anchor of every three semitones, read at the note's rate, a damper
// on release. A soft note is darker (a low-pass that opens with the key's weight; from 2.4 kHz, so the
// softest note is still plainly the grand, where 900 Hz made it a dull tone) and much quieter (loudness
// goes as the key's weight to the 1.75, was 1.3: the lines' swells are heard). Low notes sit a little
// left and high ones right. GUNDRUM_KEYS=epiano plays the electric piano described above instead.
if (CAN_FIRST) {
  for (const e of events.filter((e) => e.voice === "pluck")) {
    const { y, fade } = shots.get(e), on = Math.round(e.time * SR), hit = earAt(keysBus, e.pan);
    for (let i = 0; i < y.length && on + i < N; i++) hit(on + i, e.vel * y[i] * Math.min(1, (y.length - i) / fade));
  }
} else if (process.env.GUNDRUM_KEYS !== "epiano") {
  const PIANO = resolve(LANE, "../../fedac/native/samples/piano"), bank = new Map();
  const anchorOf = (midi) => Math.min(96, Math.max(21, 21 + 3 * Math.round((midi - 21) / 3)));
  const load = (a) => { if (!bank.has(a)) { const b = readFileSync(resolve(PIANO, `${a}.raw`)), x = new Float32Array(b.buffer.slice(b.byteOffset, b.byteOffset + (b.length & ~3))); let pk = 1e-9; for (const v of x) pk = Math.max(pk, Math.abs(v)); bank.set(a, { x, pk }); } return bank.get(a); };
  for (const e of events.filter((e) => e.voice === "keys")) {
    const a = anchorOf(e.midi), { x, pk } = load(a), rate = 2 ** ((e.midi - a) / 12), i0 = Math.round(e.time * SR), held = Math.round(e.len * STEP * SR);
    const n = Math.min(Math.floor((x.length - 2) / rate), held + Math.round(1.2 * SR)), w = Math.min(1.3, e.vel), g = w ** 1.75 / pk;
    const open = 1 - Math.exp(-2 * Math.PI * Math.min(20000, 2400 + 15000 * w ** 1.3) / SR), pan = Math.max(-.5, Math.min(.5, (e.midi - 66) / 34)), gl = Math.cos((pan + 1) * Math.PI / 4), gr = Math.sin((pan + 1) * Math.PI / 4);
    for (let i = 0, lp = 0; i < n && i0 + i < N; i++) {
      const p = i * rate, j = Math.floor(p), f = p - j, damp = i < held ? 1 : Math.exp(-(i - held) / (.22 * SR));
      lp += open * ((x[j] * (1 - f) + x[j + 1] * f) - lp);
      const v = g * lp * damp * Math.min(1, (n - i) / (.03 * SR));
      keysBus.L[i0 + i] += v * gl; keysBus.R[i0 + i] += v * gr;
    }
  }
} else {
for (const e of events.filter((e) => e.voice === "keys")) {
  const hz = 440 * 2 ** ((e.midi - 69) / 12), i0 = Math.round(e.time * SR), held = Math.round(e.len * STEP * SR), tau = 1.1 * (262 / hz) ** .35;
  const n = held + Math.round(.35 * SR), bark = .35 + 2.4 * Math.min(1.2, e.vel) ** 1.5;
  for (let i = 0; i < n && i0 + i < N; i++) {
    const t = i / SR, env = Math.min(1, i / 144) * Math.exp(-t / tau) * (i < held ? 1 : Math.exp(-(i - held) / (.06 * SR)));
    const idx = .22 + bark * Math.exp(-t / .25), tine = .22 * e.vel * Math.exp(-t / .04) * Math.sin(2 * Math.PI * hz * 7.01 * t);
    const a = Math.sin(2 * Math.PI * hz * 1.0015 * t + idx * Math.sin(2 * Math.PI * hz * 1.0015 * t)), b = Math.sin(2 * Math.PI * hz / 1.0015 * t + idx * Math.sin(2 * Math.PI * hz / 1.0015 * t));
    const sway = .28 * Math.sin(2 * Math.PI * 4.6 * (i0 + i) / SR), v = e.vel * env;
    keysBus.L[i0 + i] += v * ((.8 * a + .35 * b + tine) * (1 + sway));
    keysBus.R[i0 + i] += v * ((.35 * a + .8 * b + tine) * (1 - sway));
  }
}
for (const [ch, sign] of [["L", 1], ["R", -1]]) {
  const dark = lowpass(keysBus[ch], 4500), out = keysBus[ch];
  for (let i = 0; i < N; i++) {
    const d = (.013 + sign * .003 * Math.sin(2 * Math.PI * .6 * i / SR)) * SR, p = i - d, j = Math.floor(p), f = p - j;
    out[i] = dark[i] + (j >= 0 ? .55 * (dark[j] * (1 - f) + dark[j + 1] * f) : 0);
  }
}
}

// ── the synthesized bite ──────────────────────────────────────────────
// No recording. A crunch is something brittle breaking in many places at once, so: forty to eighty cracks,
// most of them in the first few ms and thinning out over a fifth of a second, each a click and a damped ring
// between 1.8 and 8 kHz. They are heard through a mouth: three resonances that slide from one vowel to
// another as the jaw closes (or, for two of the four mouths, opens). And the mouth is tuned: a short comb at
// the bite's pitch rings behind the cracks, so each bite sings its note.
const biteBus = { L: new Float32Array(N), R: new Float32Array(N) };
{
  let z = 404;
  const zr = () => ((z = (z * 1664525 + 1013904223) >>> 0) / 2 ** 32) * 2 - 1, u = () => (zr() + 1) / 2;
  const MOUTHS = [[[850, 1600, 2800], [320, 900, 2400]], [[550, 2000, 2700], [400, 800, 2500]], [[330, 850, 2400], [300, 2300, 3000]], [[320, 900, 2400], [900, 1500, 2900]]];
  for (const e of events.filter((e) => e.voice === "bite")) {
    const dur = .17 + .1 * u(), n = Math.round(dur * SR), x = new Float32Array(n + 2400), cracks = 40 + Math.floor(40 * u());
    for (let c = 0; c < cracks; c++) {
      const at = Math.floor(dur * u() ** 2.4 * SR), len = (.0004 + .003 * u()) * SR, f = 1800 + 6200 * u(), amp = (1 - at / n) ** 1.5 * (.4 + .6 * u()), ph = 6.28 * u();
      for (let j = 0; j < 6 * len && at + j < x.length; j++) x[at + j] += amp * (Math.exp(-j / len) * Math.sin(2 * Math.PI * f * j / SR + ph) + (j < len ? .6 * zr() * (1 - j / len) : 0));
    }
    const [from, to] = MOUTHS[e.vowel % 4], P = Math.round(SR / (440 * 2 ** ((e.midi - 69) / 12))), comb = new Float32Array(P);
    const i0 = Math.round(e.time * SR), ear = earAt(biteBus, e.pan), lo = [0, 0, 0], bp = [0, 0, 0];
    for (let i = 0; i < x.length && i0 + i < N; i++) {
      const w = Math.min(1, i / n), sung = x[i] + .82 * comb[i % P];
      comb[i % P] = sung;
      let out = .3 * x[i] + .22 * sung;
      for (let k = 0; k < 3; k++) {
        const fc = from[k] * (to[k] / from[k]) ** w, g = 2 * Math.sin(Math.PI * fc / SR), h = sung - lo[k] - .09 * bp[k];
        bp[k] += g * h; lo[k] += g * bp[k]; out += [.9, .7, .45][k] * bp[k];
      }
      ear(i0 + i, e.vel * out * Math.min(1, (x.length - i) / 1200));
    }
  }
}
const drinkBus = clips("drink"), brushBus = clips("brush"), whooshBus = clips("whoosh"), sheepBus = clips("sheep"), stampBus = clips("stamp"), cuckooBus = clips("cuckoo"), donkeyBus = clips("donkey"), springBus = clips("spring"), mouseBus = clips("mouse");
const voxBus = clips("vox");
const implodeBus = { L: new Float32Array(N), R: new Float32Array(N) }, bulletBus = { L: new Float32Array(N), R: new Float32Array(N) };
{
  let z = 77;
  const zr = () => ((z = (z * 1664525 + 1013904223) >>> 0) / 2 ** 32) * 2 - 1;
  for (const e of events.filter((e) => e.voice === "implode")) {
    const T = Math.round(e.time * SR), D = Math.round(e.dur * SR), i0 = T - D;
    const left = earMoving(implodeBus), right = earMoving(implodeBus), mid = earAt(implodeBus, 0);
    let lp1 = 0, lp2 = 0, ph = 0;
    for (let i = 0; i < D; i++) {
      const u = i / D, fc = 250 * 32 ** u, a = 1 - Math.exp(-2 * Math.PI * fc / SR), amp = u ** 3;
      lp1 += a * (zr() - lp1); lp2 += a * (zr() - lp2);
      const back = D - i, g = back < grenade.length ? .9 * grenade[back] * u ** 1.5 : 0;      // the grenade, backwards, landing on T
      const wide = (1 - u) ** .8 * .95;
      if (e.kind === "spiral") {
        const turn = 2 * Math.PI * 2.5 * (1 - u) ** 1.4, p = Math.sin(turn) * wide;
        left(i0 + i, amp * lp1 + g, p); right(i0 + i, amp * lp2, -p);
      } else { left(i0 + i, amp * lp1 + .5 * g, -wide); right(i0 + i, amp * lp2 + .5 * g, wide); }
      ph += 2 * Math.PI * (28 * (80 / 28) ** u) / SR;
      mid(i0 + i, .5 * u * u * Math.sin(ph));
    }
    for (let i = 0; i < .12 * SR; i++) mid(T + i, (i < 96 ? .8 * zr() * (1 - i / 96) : 0) + Math.sin(2 * Math.PI * 55 * i / SR) * Math.exp(-i / (.05 * SR)));
  }
  for (const e of events.filter((e) => e.voice === "bullet")) {
    const t0 = Math.round(e.time * SR), ear = earMoving(bulletBus);
    if (e.kind === "zip") {
      // a straight line past the head: x from −14 m to +14 m at 260 m/s, closest at miss metres (at t0)
      const v = 260, dur = 28 / v, n = Math.round(dur * SR), c = 343;
      let lp = 0, bp = 0, ph = 0;
      for (let i = 0; i < n; i++) {
        const tt = i / SR - dur / 2, x = v * tt, r = Math.hypot(x, e.miss), az = Math.atan2(x, e.miss) / (Math.PI / 2);
        const pan = e.from + (e.to - e.from) * (az + 1) / 2, doppler = c / (c + v * x / r), amp = Math.min(3, 1 / r) * e.vel;
        const f = e.pitch * doppler, w = 2 * Math.sin(Math.PI * Math.min(f, 9000) / SR), nz = zr();
        const hp = nz - lp - .35 * bp; bp += w * hp; lp += w * bp;                  // a whistle in the air around the round
        ph += 2 * Math.PI * f * .55 / SR;
        ear(t0 - Math.round(n / 2) + i, amp * (.55 * bp + .12 * Math.sin(ph)), pan);
      }
      const crack = Math.round(.0003 * SR);                                             // the shock wave: an N-wave at closest approach
      for (let i = 0; i < 2 * crack; i++) ear(t0 + i, e.vel * (1.4 / e.miss) * (1 - i / crack), (e.from + e.to) / 2);
    } else {
      const ping = [3100 + 400 * zr(), 4700 + 500 * zr()];
      for (let i = 0; i < .04 * SR; i++) {
        const t = i / SR, v = e.vel * ((i < .004 * SR ? .9 * zr() : 0) + .35 * Math.exp(-t / .012) * (Math.sin(2 * Math.PI * ping[0] * t) + .7 * Math.sin(2 * Math.PI * ping[1] * t)));
        ear(t0 + i, v, e.from);
      }
      const dur = .45 + .25 * Math.abs(zr()), n = Math.round(dur * SR), spin = 26 + 14 * Math.abs(zr());
      let ph = 0, lp = 0;
      for (let i = 0; i < n; i++) {
        const u = i / n, f = e.pitch * (1 - .5 * u), amp = e.vel * .7 * Math.exp(-u * 3) * (.6 + .4 * Math.sin(2 * Math.PI * spin * i / SR));
        ph += 2 * Math.PI * f / SR;
        const a = 1 - Math.exp(-2 * Math.PI * (9000 - 6500 * u) / SR); lp += a * (Math.sin(ph) + .25 * zr() - lp);
        ear(t0 + Math.round(.012 * SR) + i, amp * lp, e.from + (e.to - e.from) * u ** .7);
      }
    }
  }
}
const popBus = { L: new Float32Array(N), R: new Float32Array(N) };
for (const e of events.filter((e) => e.voice === "pop")) {
  const f0 = 440 * 2 ** ((e.midi - 69) / 12), i0 = Math.round(e.time * SR), n = Math.round(.06 * SR);
  const ear = earAt(popBus, e.pan);
  let ph = 0;
  for (let i = 0; i < n && i0 + i < N; i++) {
    const t = i / SR, hz = f0 * 1.5 ** Math.min(1, t / .018);
    ph += 2 * Math.PI * hz / SR;
    const v = e.vel * (Math.min(1, t / .0008) * Math.exp(-t / .016) * Math.sin(ph) + (i < 24 ? .5 * (1 - i / 24) * (i % 2 ? 1 : -1) : 0));
    ear(i0 + i, v);
  }
}
const hiBus = sines("hi", { attack: .018, release: .3, glide: .07, decay: .22, sustain: .55, vibDepth: .16, vibOnset: .1 });
// the chords: swell in over a third of a second, settle slowly, ring out for over a second
const padBus = sines("pad", { attack: .6, release: 2.8, glide: .25, decay: 1.4, sustain: .8 });

const bellBus = { L: new Float32Array(N), R: new Float32Array(N) }, gongBus = { L: new Float32Array(N), R: new Float32Array(N) };
events.filter((e) => e.voice === "bell").forEach((e, j) => {
  const { y, pan } = shots.get(e), b = bellBus;
  const ear = earAt(b, pan), i0 = Math.round(e.time * SR);
  for (let i = 0; i < y.length && i0 + i < N; i++) ear(i0 + i, y[i] * e.vel);
});

// ── explosions: guns layered, a sub drop, far off or crossing ─────────
const boomBus = { L: new Float32Array(N), R: new Float32Array(N) }, boomSendL = new Float32Array(N), boomSendR = new Float32Array(N), drop = new Float32Array(N);
for (const e of events.filter((e) => e.voice === "boom")) {
  const { pan, travel = 0, dist, layers, drop: sub } = e.boom, [p0, p1] = Array.isArray(pan) ? pan : [pan, pan];
  const len = Math.min(6.5 * SR, Math.max(...layers.map((g) => whole(g).length)));
  let src = new Float32Array(len);
  for (const g of layers) { const x = whole(g), w = g.startsWith("distant") ? .7 : 1; for (let i = 0; i < Math.min(len, x.length); i++) src[i] += w * x[i]; }
  src = lowpass(src, 14000 / (1 + dist / 3));                  // air takes the top off with distance
  const g = e.vel * (dist / 4) ** -.35, i0 = Math.round(e.time * SR);
  for (let i = 0; i < len && i0 + i < N; i++) {
    const f = travel ? Math.min(1, i / (travel * SR)) : 0, p = p0 + (p1 - p0) * f * f * (3 - 2 * f), th = (p + 1) * Math.PI / 4;
    const v = src[i] * g;
    boomBus.L[i0 + i] += v * Math.cos(th); boomBus.R[i0 + i] += v * Math.sin(th);
    boomSendL[i0 + i] += v * (.6 + .4 * Math.cos(th)); boomSendR[i0 + i] += v * (.6 + .4 * Math.sin(th));
  }
  if (sub) for (let i = 0, ph = 0; i < 2 * SR && i0 + i < N; i++) {
    const t = i / SR, hz = 30 + 60 * Math.exp(-t / .35);
    ph += 2 * Math.PI * hz / SR;
    drop[i0 + i] += e.vel * Math.min(1, i / 200) * Math.exp(-t / .55) * Math.sin(ph);
  }
}

// ── balance: every bus to its level, measured where it is playing ─────
function loudPart(L, R) {
  const B = 2400, blocks = [];
  for (let a = 0; a + B <= N; a += B) { let s = 0; for (let i = a; i < a + B; i++) s += L[i] * L[i] + (R ? R[i] * R[i] : 0); blocks.push(s / B); }
  const top = Math.max(...blocks), on = blocks.filter((b) => b > top * .01);
  return Math.sqrt(on.reduce((a, b) => a + b, 0) / on.length);
}
const soft = (v, knee = .5) => { const a = Math.abs(v); return a < knee ? v : Math.sign(v) * (knee + (1 - knee) * Math.tanh((a - knee) / (1 - knee))); };
const levels = {};
for (const [v, b] of Object.entries(bus)) {
  const g = 10 ** (KIT[v].level / 20) / (loudPart(b.L, b.R) || 1);
  for (let i = 0; i < N; i++) { b.L[i] = soft(b.L[i] * g, .75); b.R[i] = soft(b.R[i] * g, .75); }
  levels[v] = { gainDb: dB(g) };
}
{ const g = 10 ** (SUB_LEVEL / 20) / loudPart(subBus); for (let i = 0; i < N; i++) subBus[i] = soft(subBus[i] * g, .7); levels.sub = { gainDb: dB(g) }; }
// the clean layers are set against the driven mix, and are never clipped
const CLEAN = { brush: [brushBus, -23], whoosh: [whooshBus, -21], implode: [implodeBus, -21], bullet: [bulletBus, -29], keys: [keysBus, CAN_FIRST ? -18.5 : -15.5], bite: [biteBus, -24], drink: [drinkBus, -25], sheep: [sheepBus, -17], stamp: [stampBus, -15], cuckoo: [cuckooBus, -20], rock: [rockBus, -16], spring: [springBus, -22], mouse: [mouseBus, -27], donkey: [donkeyBus, -19], upright: [uprightBus, -15.5], pop: [popBus, -21], mid: [midBus, -19], hi: [hiBus, -18], pad: [padBus, -18], bell: [bellBus, -18.5], gong: [gongBus, -20], boom: [boomBus, -22] };
// (the release: the lines in the sine are the song's voice, so they are 1.5 dB up and the sine chords 1 down;
// the bell and the music box half a dB up; the stamp well down, and then set back)
if (RELEASE) Object.assign(CLEAN, { hi: [hiBus, -16.5], pad: [padBus, -17.8], bell: [bellBus, -18], stamp: [stampBus, -14] });   // (pad -19 before "more ambient")
// (the release's mid synth is the hook, the second theme, so it stands with the sung line: −17.5, not −19)
if (RELEASE) CLEAN.mid = [midBus, -17.5];
if (VOX) CLEAN.vox = [voxBus, -17.5];
const scale = (b, to) => { const lp = loudPart(b.L, b.R); if (!(lp > 0)) return null; const g = 10 ** (to / 20) / lp; for (let i = 0; i < N; i++) { b.L[i] *= g; b.R[i] *= g; } return dB(g); };
for (const [v, [b, to]] of Object.entries(CLEAN)) levels[v] = { gainDb: scale(b, to), loudRms: to };
// the pump: the chords, the keys and the chime dip under every kick and swell back between them
{ const pump = kickDuck(.4, .11); for (const b of [padBus, keysBus, bellBus, hiBus]) for (let i = 0; i < N; i++) { b.L[i] *= pump[i]; b.R[i] *= pump[i]; } }
{ const g = 10 ** (-17 / 20) / loudPart(boomSendL, boomSendR); for (let i = 0; i < N; i++) { boomSendL[i] *= g; boomSendR[i] *= g; } }
{ const g = 10 ** (-19 / 20) / loudPart(drop); for (let i = 0; i < N; i++) drop[i] *= g; levels.drop = { gainDb: dB(g), loudRms: -19 }; }

// ── the space ─────────────────────────────────────────────────────────
// A room for the guns (as version 1) and a long hall for everything far off.
function room(send, seed) {
  let s = seed;
  const rnd = () => ((s = (s * 1664525 + 1013904223) >>> 0) / 2 ** 32), out = new Float32Array(N);
  for (let k = 0; k < 36; k++) {
    const ms = 8 + 240 * rnd() ** 1.6, d = Math.round(ms * SR / 1000), g = (rnd() < .5 ? -1 : 1) * .5 * 10 ** (-3 * ms / 260);
    for (let i = d; i < N; i++) out[i] += send[i - d] * g;
  }
  return lowpass(out, 6000);
}
// eight delay lines through a Hadamard matrix, darker as they ring
function hall(inL, inR, { rt60, damp, size = 1 }) {
  const lens = [1931, 2213, 2617, 2903, 3329, 3761, 4127, 4549].map((n) => Math.round(n * size));
  const line = lens.map((n) => new Float32Array(n)), at = new Int32Array(8), lp = new Float64Array(8), h = new Float64Array(8);
  const fb = lens.map((n) => 10 ** (-3 * n / SR / rt60)), a = Math.exp(-2 * Math.PI * damp / SR);
  const L = new Float32Array(N), R = new Float32Array(N);
  for (let i = 0; i < N; i++) {
    for (let k = 0; k < 8; k++) { const y = line[k][at[k]]; lp[k] = (1 - a) * y + a * lp[k]; h[k] = lp[k]; }
    L[i] = (h[0] - h[2] + h[4] - h[6]) * .5; R[i] = (h[1] - h[3] + h[5] - h[7]) * .5;
    for (let s = 1; s < 8; s <<= 1) for (let k = 0; k < 8; k++) if (!(k & s)) { const x = h[k], y = h[k + s]; h[k] = x + y; h[k + s] = x - y; }
    for (let k = 0; k < 8; k++) { line[k][at[k]] = h[k] * fb[k] / Math.sqrt(8) + (k & 1 ? inR[i] : inL[i]) * .3; if (++at[k] === lens[k]) at[k] = 0; }
  }
  return { L, R };
}
const onePole = (x, hz) => { const a = Math.exp(-2 * Math.PI * hz / SR); for (let i = 0, s = 0; i < N; i++) x[i] = s = (1 - a) * x[i] + a * s; };
// Place a stereo bus at an azimuth and a distance: the direct sound loses
// level and top with distance, six early reflections (near wall, then far
// wall) arrive sooner after it the farther it is, and the sends get a pre-
// delay that shrinks with distance.
const ER = [4.5, 7.5, 11, 15, 21, 29];
const roomSend = new Float32Array(N), hallL = new Float32Array(N), hallR = new Float32Array(N), placed = {};
function place(name, b, { pan, dist, wet = 0, far = 0 }) {
  if (dist > 0) {
    const g = Math.min(1.1, (dist / 1.5) ** -.35), fc = 18000 / (1 + dist / 2.5);
    onePole(b.L, fc); onePole(b.R, fc);
    const mono = new Float32Array(N);
    for (let i = 0; i < N; i++) { b.L[i] *= g; b.R[i] *= g; mono[i] = .5 * (b.L[i] + b.R[i]); }
    onePole(mono, 5000);
    const [near, away] = pan >= 0 ? [b.R, b.L] : [b.L, b.R];
    ER.forEach((ms, k) => {
      const d = Math.round(ms / (1 + dist / 5) * SR / 1000), gk = .3 * .8 ** k * dist / (dist + 2), side = k % 2 ? away : near;
      for (let i = N - 1; i >= d; i--) side[i] += mono[i - d] * gk;
    });
  }
  const pd = Math.round(Math.max(2, 22 - 3 * dist) * SR / 1000), sendW = wet * (.6 + .25 * dist);
  for (let i = 0; i + pd < N; i++) {
    roomSend[i + pd] += (b.L[i] + b.R[i]) * .7 * sendW;
    hallL[i + pd] += b.L[i] * far; hallR[i + pd] += b.R[i] * far;
  }
  placed[name] = { pan, dist, wet: +sendW.toFixed(3), hall: far, preDelayMs: +(pd / SR * 1000).toFixed(1) };
}
const L = new Float32Array(N), R = new Float32Array(N);
for (const [v, b] of Object.entries(bus)) {
  if (v !== "kick") place(v, b, { pan: KIT[v].pan, dist: KIT[v].dist, wet: KIT[v].wet, far: .02 * Math.max(0, KIT[v].dist - 1) });
  for (let i = 0; i < N; i++) { L[i] += b.L[i]; R[i] += b.R[i]; }
}
placed.kick = { pan: 0, dist: 0, dry: true }; placed.sub = { pan: 0, dist: 0, dry: true };
const wetL = room(roomSend, 7), wetR = room(roomSend, 1311);
for (let i = 0; i < N; i++) { const s = subBus[i] * Math.SQRT1_2; L[i] += wetL[i] + s; R[i] += wetR[i] + s; }
const DYN = new Float32Array(N);
for (let i = 0, j = 0; i < N; i++) {
  const step = i / SR / STEP;
  while (j < dynSteps.length - 1 && dynSteps[j + 1] <= step) j++;
  const db = step <= dynSteps[0] ? dynDb[0] : j >= dynSteps.length - 1 ? dynDb.at(-1)
    : lerp(dynDb[j], dynDb[j + 1], (step - dynSteps[j]) / (dynSteps[j + 1] - dynSteps[j]));
  DYN[i] = 10 ** (db / 20);
}
for (let i = 0; i < N; i++) { L[i] *= DYN[i]; R[i] *= DYN[i]; }

// ── master: the guns drive into a soft knee; the clean layers join after ──
const CEIL = 10 ** (-1.5 / 20), LOOK = 240;
let kneed = 0, sounding = 0;
for (let i = 0; i < N; i++) {
  const l = L[i] * DRIVE, r = R[i] * DRIVE, top = Math.max(Math.abs(l), Math.abs(r));
  if (top > .01) sounding++; if (top > .5) kneed++;
  L[i] = soft(l); R[i] = soft(r);
}
place("brush", brushBus, { pan: 0, dist: 1.6, wet: .15, far: .05 });
place("whoosh", whooshBus, { pan: 0, dist: 0, wet: .2, far: .1 });
place("implode", implodeBus, { pan: 0, dist: 0, wet: .2, far: .25 });
place("bullet", bulletBus, { pan: 0, dist: 0, wet: .25, far: .12 });
place("keys", keysBus, { pan: 0, dist: 0, wet: CAN_FIRST ? .08 : .2, far: CAN_FIRST ? .09 : .22 });
place("bite", biteBus, { pan: .1, dist: 1.2, wet: .14, far: .08 });
place("drink", drinkBus, { pan: 0, dist: 1.2, wet: .15, far: .08 });
place("sheep", sheepBus, { pan: 0, dist: 4, wet: .25, far: .3 });
// (the release's stamp at the back of the room, more room than voice)
// (@jeffrey 2026-12-09, after v3: "can we add aesthetic dot computer audio stamp": at −19, 7 m back and dark from
// 2 kHz it sat about 15 dB under the mix and was not heard; now −14, 4.5 m back, dark from 3.2 kHz, so its words
// come through, still behind the head and in the room)
place("stamp", stampBus, RELEASE ? { pan: 0, dist: 4.5, wet: .35, far: .35 } : { pan: 0, dist: 2.2, wet: .45, far: .1 });
if (VOX) place("vox", voxBus, { pan: 0, dist: .45, wet: .1, far: .075 });
place("cuckoo", cuckooBus, { pan: 0, dist: 5, wet: .3, far: .25 });
place("rock", rockBus, { pan: 0, dist: 0, wet: .1, far: .04 });
place("spring", springBus, { pan: 0, dist: 2.5, wet: .3, far: .15 });
place("mouse", mouseBus, { pan: 0, dist: 1.5, wet: .15, far: .05 });
place("donkey", donkeyBus, { pan: .3, dist: 3.5, wet: .2, far: .25 });
place("upright", uprightBus, { pan: -.12, dist: 1.2, wet: .12, far: .02 });
place("pop", popBus, { pan: 0, dist: 3, wet: .3, far: .3 });
place("mid", midBus, { pan: -.2, dist: 2.2, wet: .25, far: .12 });
// (the release brings the sung lines and the bell nearer, so they are clearer and keep more of their top)
place("hi", hiBus, { pan: .3, dist: RELEASE ? 2 : 3, far: .3 });
place("pad", padBus, { pan: 0, dist: 4, far: .4 });
place("bell", bellBus, { pan: 0, dist: RELEASE ? 3.5 : 5, far: .5 });
place("gong", gongBus, { pan: -.15, dist: 7, far: .5 });
// ── the cathedral ─────────────────────────────────────────────────────
// A stone church behind the room: 65 ms before anything comes back, four sparse early reflections off far
// walls, then an 8.5 s tail that is dark from 2.2 kHz. It is sent to by voice (the robot cries, the bites,
// the bowls and chime, the call, the keys, the drinks, a little of the lead and the slap; never the low drum
// or the bass) and by moment: everything sent in the breaks and on the last chord, most of it in the intro,
// a third of it in the grooves, where the tail also ducks under each kick.
const cathSendL = new Float32Array(N), cathSendR = new Float32Array(N), cathAmount = new Float32Array(N);
{
  // (the release by kind: the walk in a little drier than the 11-28 intro, so each new part is heard plainly)
  // (@jeffrey 2026-12-09, on the edit: "make it a little more ambient": the release sends half again as much
  // of the grooves and drops to the cathedral, .5 not .34, the walk in .75 not .6, the walk home all of it,
  // and the church itself is 1.4 dB louder)
  const where = RELEASE ? movements.map((m) => ({ intro: .75, break: 1, outro: 1 })[m.kind] ?? .5) : [.75, .34, 1, .34, .34, 1, .34], last = movements.at(-1), close = (last.start + last.bars * BAR - BAR) * STEP;
  for (let i = 0, k = 0; i < N; i++) {
    const t = i / SR, step = t / STEP;
    while (k < movements.length - 1 && movements[k + 1].start <= step) k++;
    const m = movements[k], into = (step - m.start) / BAR, left = m.bars - into;
    let a = where[k] ?? .34;
    if (into < .5 && k > 0) a = lerp(where[k - 1] ?? a, a, into * 2);          // half a bar to cross between sections
    if (left < 1 && (where[k + 1] ?? 0) > a) a = lerp(a, .8, 1 - left);        // the bar before a break leans in
    cathAmount[i] = t >= close ? 1 : a;
  }
  const feed = [[bus.cry, 1], [bus.crunch, .45], [biteBus, .8], [bellBus, 1], [hiBus, 1], [padBus, .5], [keysBus, .7], [drinkBus, .8], [bus.S, .4], [bus.snare, .25], [bus.A, .2], [popBus, .8]];
  if (RELEASE) feed.push([stampBus, 1]);
  const pre = Math.round(.065 * SR), taps = [[.09, .5], [.142, -.4], [.213, .35], [.331, -.28]].map(([sec, g]) => [Math.round(sec * SR), g]);
  for (const [b, w] of feed) for (let i = 0; i + pre < N; i++) { const a = w * cathAmount[i]; cathSendL[i + pre] += a * b.L[i]; cathSendR[i + pre] += a * b.R[i]; }
  for (const ch of [cathSendL, cathSendR]) { const dry = ch.slice(); for (const [d, g] of taps) for (let i = d; i < N; i++) ch[i] += g * dry[i - d]; }
}
const cathedral = hall(cathSendL, cathSendR, { rt60: 8.5, damp: 2200, size: 1.75 });
{ const duck = kickDuck(.5, .14), cg = RELEASE ? 1 : .85; for (let i = 0; i < N; i++) { cathedral.L[i] *= cg * duck[i]; cathedral.R[i] *= cg * duck[i]; } }
const space = hall(hallL, hallR, { rt60: 3.6, damp: 4800, size: 1.15 });
const boomHall = hall(boomSendL, boomSendR, { rt60: 5.5, damp: 3200, size: 1.35 });
placed.boom = events.filter((e) => e.voice === "boom").map((e) => ({ at: +e.time.toFixed(2), ...e.boom }));
const boomDuck = kickDuck(.72, .08);
// GUNDRUM_STEMS=1 also writes the mix in six groups (out/stems-gunrunmicro) for the spatial master: the kit
// (guns, sub and their room, after the knee), the grand, the tones, the voices and snacks, the effects and
// booms, and the halls. They take the leveller's gain below and not the limiter's.
// (The release adds a seventh, the stamp, which the spatial master sets behind the head.)
const STEMS = stemDir ? Object.fromEntries(["kit", "keys", "tones", "voices", "fx", "space", ...(RELEASE ? ["stamp"] : []), ...(VOX ? ["vox"] : [])].map((k) => [k, { L: new Float32Array(N), R: new Float32Array(N) }])) : null;
if (STEMS) { STEMS.kit.L.set(L); STEMS.kit.R.set(R); }
if (STEMS) for (let i = 0; i < N; i++) {
  const d = boomDuck[i], dm = drop[i] * d * Math.SQRT1_2, g = DYN[i];
  for (const ch of ["L", "R"]) {
    STEMS.keys[ch][i] = keysBus[ch][i] * g;
    STEMS.tones[ch][i] = (popBus[ch][i] + midBus[ch][i] + hiBus[ch][i] + padBus[ch][i] + bellBus[ch][i] + gongBus[ch][i]) * g;
    if (RELEASE) STEMS.stamp[ch][i] = stampBus[ch][i] * g;
    if (VOX) STEMS.vox[ch][i] = voxBus[ch][i] * g;
    STEMS.voices[ch][i] = ((RELEASE ? 0 : stampBus[ch][i]) + cuckooBus[ch][i] + biteBus[ch][i] + drinkBus[ch][i] + sheepBus[ch][i] + springBus[ch][i] + mouseBus[ch][i] + donkeyBus[ch][i]) * g;
    STEMS.fx[ch][i] = (brushBus[ch][i] + whooshBus[ch][i] + implodeBus[ch][i] + bulletBus[ch][i] + rockBus[ch][i] + uprightBus[ch][i]) * g + boomBus[ch][i] * d + dm;
    STEMS.space[ch][i] = (space[ch][i] + cathedral[ch][i]) * g + .5 * boomHall[ch][i] * d;
  }
}
for (let i = 0; i < N; i++) {
  const d = boomDuck[i], dm = drop[i] * d * Math.SQRT1_2;
  const g = DYN[i];
  L[i] += (stampBus.L[i] + cuckooBus.L[i] + brushBus.L[i] + whooshBus.L[i] + implodeBus.L[i] + bulletBus.L[i] + keysBus.L[i] + biteBus.L[i] + drinkBus.L[i] + sheepBus.L[i] + rockBus.L[i] + springBus.L[i] + mouseBus.L[i] + donkeyBus.L[i] + uprightBus.L[i] + popBus.L[i] + midBus.L[i] + hiBus.L[i] + padBus.L[i] + bellBus.L[i] + gongBus.L[i] + space.L[i] + cathedral.L[i] + voxBus.L[i]) * g + (boomBus.L[i] + .5 * boomHall.L[i]) * d + dm;
  R[i] += (stampBus.R[i] + cuckooBus.R[i] + brushBus.R[i] + whooshBus.R[i] + implodeBus.R[i] + bulletBus.R[i] + keysBus.R[i] + biteBus.R[i] + drinkBus.R[i] + sheepBus.R[i] + rockBus.R[i] + springBus.R[i] + mouseBus.R[i] + donkeyBus.R[i] + uprightBus.R[i] + popBus.R[i] + midBus.R[i] + hiBus.R[i] + padBus.R[i] + bellBus.R[i] + gongBus.R[i] + space.R[i] + cathedral.R[i] + voxBus.R[i]) * g + (boomBus.R[i] + .5 * boomHall.R[i]) * d + dm;
}
// ── a slow leveller before the limiter: the level over 0.4 s is drawn halfway toward the track's own
// loud-part level (±6 dB at most), easing over about a second, so a passage doesn't swell or sag and the
// limiter only catches peaks. (The limiter was taking up to 17 dB off loud hits and the level fell after
// every kick and bass note: @jeffrey heard "a weird attenuation" at 0:38.) The release goes without it: it is
// what held the 11-28 print to a loudness range of 2.7 LU, and the spatial master's limiter catches the peaks.
if (!RELEASE) {
  const win = Math.round(.4 * SR), hop = Math.round(.05 * SR), lev = [];
  for (let i = 0; i < N; i += hop) {
    let e = 0; const a = Math.max(0, i - win / 2), b = Math.min(N, i + win / 2);
    for (let j = a; j < b; j += 4) e += L[j] * L[j] + R[j] * R[j];
    lev.push(Math.sqrt(e / Math.max(1, (b - a) / 4) / 2) + 1e-9);
  }
  const loud = [...lev].sort((x, y) => x - y)[Math.floor(lev.length * .7)];
  let g = 1;
  const gains = lev.map((v) => { const want = Math.min(2, Math.max(.5, (loud / v) ** .5)); g += (want - g) * (want < g ? .25 : .05); return g; });
  for (let i = 0; i < N; i++) { const k = i / hop, j = Math.min(gains.length - 1, Math.floor(k)), f = Math.min(1, k - j);
    const gg = gains[j] * (1 - f) + (gains[j + 1] ?? gains[j]) * f; L[i] *= gg; R[i] *= gg;
    if (STEMS) for (const st of Object.values(STEMS)) { st.L[i] *= gg; st.R[i] *= gg; } }
}
if (ending) {
  for (const pair of [{ L, R }, ...Object.values(STEMS ?? {})]) {
    for (let i = 0; i < ending.length; i++) {
      const j = frames - ending.length + i;
      pair.L[j] *= ending[i]; pair.R[j] *= ending[i];
    }
  }
}
if (STEMS) writeStems(stemDir, STEMS);
// stems for pop/bin/spatial-master.mjs: 32-bit float stereo, one file a group
function writeStems(dir, stems) {
  mkdirSync(dir, { recursive: true });
  for (const [name, s] of Object.entries(stems)) {
    const n = frames, wav = Buffer.alloc(44 + n * 8);
    wav.write("RIFF", 0); wav.writeUInt32LE(36 + n * 8, 4); wav.write("WAVEfmt ", 8); wav.writeUInt32LE(16, 16);
    wav.writeUInt16LE(3, 20); wav.writeUInt16LE(2, 22); wav.writeUInt32LE(SR, 24); wav.writeUInt32LE(SR * 8, 28);
    wav.writeUInt16LE(8, 32); wav.writeUInt16LE(32, 34); wav.write("data", 36); wav.writeUInt32LE(n * 8, 40);
    for (let i = 0; i < n; i++) { wav.writeFloatLE(s.L[i], 44 + i * 8); wav.writeFloatLE(s.R[i], 48 + i * 8); }
    writeFileSync(resolve(dir, `${name}.wav`), wav);
  }
  console.log(`  stems → ${dir}: ${Object.keys(stems).join(" ")}`);
}

// ── measure (nothing is played) ───────────────────────────────────────
for (const v of [...Object.keys(KIT), "sub"]) {
  const mine = events.filter((e) => e.voice === v), b = v === "sub" ? { L: subBus, R: null } : bus[v];
  let pk = 0; for (let i = 0; i < N; i++) pk = Math.max(pk, Math.abs(b.L[i]), b.R ? Math.abs(b.R[i]) : 0);
  const vels = mine.map((e) => e.vel), ms = mine.map((e) => e.midi), off = [];
  if (b.R && v !== "orn") mine.forEach((e, i) => {                 // attacks out of near-silence, against their scheduled time
    if (i && e.time - mine[i - 1].time < .25) return;
    const c = Math.round(e.time * SR), a = Math.max(0, c - 480), z = Math.min(N, c + 960);
    let top = 0; for (let j = a; j < z; j++) top = Math.max(top, Math.abs(b.L[j]) + Math.abs(b.R[j]));
    for (let j = a; j < z; j++) if (Math.abs(b.L[j]) + Math.abs(b.R[j]) > .12 * top) { off.push(Math.abs(j - c) / SR * 1000); break; }
  });
  Object.assign(levels[v], {
    hits: mine.length, loudRms: dB(loudPart(b.L, b.R) / (b.R ? Math.SQRT2 : 1)), peak: dB(pk),
    range: `${name(Math.min(...ms))}–${name(Math.max(...ms))}`, semitones: Math.max(...ms) - Math.min(...ms),
    transposed: v === "sub" ? "synth" : `${Math.min(...mine.map((e) => e.semis))}…+${Math.max(...mine.map((e) => e.semis))}`,
    timed: off.length, worstMs: +Math.max(0, ...off).toFixed(2),
    velocity: `${Math.min(...vels).toFixed(2)}–${Math.max(...vels).toFixed(2)}`, dynamicsDb: dB(Math.max(...vels) / Math.min(...vels)),
  });
}
// every attack found in the drum mix against the nearest scheduled hit (the tuplets are off the grid by design)
function timing() {
  const dl = new Float32Array(N);
  for (const [v, b] of Object.entries(bus)) if (v !== "orn") for (let i = 0; i < N; i++) dl[i] += Math.abs(b.L[i]) + Math.abs(b.R[i]);
  const times = events.filter((e) => e.voice in KIT && e.voice !== "orn").map((e) => e.time).sort((a, b) => a - b);
  const hop = 48, n = Math.floor(N / hop), env = new Float32Array(n), errs = [];
  for (let i = 0; i < n; i++) { let p = 0; for (let j = 0; j < hop; j++) p = Math.max(p, dl[i * hop + j]); env[i] = p; }
  for (let i = 12, k = 0; i < n; i++) {
    let before = 0; for (let j = i - 12; j < i - 1; j++) before = Math.max(before, env[j]);
    if (env[i] > .08 && env[i] > 2.2 * before) {
      const t = i * hop / SR;
      while (k < times.length - 1 && Math.abs(times[k + 1] - t) <= Math.abs(times[k] - t)) k++;
      errs.push(Math.abs(times[k] - t) * 1000); i += 16;
    }
  }
  errs.sort((a, b) => a - b);
  return { attacks: errs.length, medianMs: +errs[errs.length >> 1].toFixed(2), within3ms: +(errs.filter((e) => e <= 3).length / errs.length).toFixed(3), worstMs: +errs.at(-1).toFixed(2) };
}
if (only) return { levels, placed, timing: timing() };
if (ending) N = frames;
const preL = L.slice(), preR = R.slice();

// a look-ahead limiter that also watches the peaks between samples
const SINC = [.25, .5, .75].map((f) => Array.from({ length: 16 }, (_, k) => { const x = k - 7 - f, w = .5 + .5 * Math.cos(Math.PI * x / 8); return Math.sin(Math.PI * x) / (Math.PI * x) * w; }));
const between = (x, i) => {
  let p = Math.abs(x[i]);
  if (p < .3 || i < 8 || i > N - 9) return p;
  for (const taps of SINC) { let v = 0; for (let k = 0; k < 16; k++) v += x[i - 7 + k] * taps[k]; p = Math.max(p, Math.abs(v)); }
  return p;
};
const need = new Float32Array(N), ahead = new Float32Array(N), gr = new Float32Array(N), fadeN = ending ? 0 : Math.round(1.5 * SR);
function limit(makeup) {
  for (let i = 0; i < N; i++) { L[i] = preL[i] * makeup; R[i] = preR[i] * makeup; }
  for (let i = 0, g = 1; i < N; i++) {
    const p = Math.max(between(L, i), between(R, i), i ? between(L, i - 1) : 0, i ? between(R, i - 1) : 0);
    g = Math.min(p > CEIL ? CEIL / p : 1, g + (1 - g) * .0004);
    need[i] = g;
  }
  for (let i = 0; i < N; i++) { let m = 1; for (let j = i, e = Math.min(N, i + LOOK); j < e; j++) if (need[j] < m) m = need[j]; ahead[i] = m; }
  for (let i = 0, sum = 0; i < N; i++) {
    sum += ahead[i] - (i >= LOOK ? ahead[i - LOOK] : 0);
    gr[i] = sum / Math.min(LOOK, i + 1);
    const out = gr[i] * (i > N - fadeN ? ((N - i) / fadeN) ** 2 : 1);
    L[i] *= out; R[i] *= out;
  }
}

// ── write, measure, and trim the make-up gain toward −10 LUFS ─────────
const WAV = base + ".wav", MP3 = base + ".mp3";
function writeWav() {
  const wav = Buffer.alloc(44 + N * 6);
  wav.write("RIFF", 0); wav.writeUInt32LE(36 + N * 6, 4); wav.write("WAVEfmt ", 8); wav.writeUInt32LE(16, 16);
  wav.writeUInt16LE(1, 20); wav.writeUInt16LE(2, 22); wav.writeUInt32LE(SR, 24); wav.writeUInt32LE(SR * 6, 28);
  wav.writeUInt16LE(6, 32); wav.writeUInt16LE(24, 34); wav.write("data", 36); wav.writeUInt32LE(N * 6, 40);
  for (let i = 0; i < N; i++) {
    wav.writeIntLE(Math.round(Math.max(-1, Math.min(1, L[i])) * 8388607), 44 + i * 6, 3);
    wav.writeIntLE(Math.round(Math.max(-1, Math.min(1, R[i])) * 8388607), 47 + i * 6, 3);
  }
  writeFileSync(WAV, wav);
}
const loudness = (file) => {
  const log = spawnSync("ffmpeg", ["-nostats", "-i", file, "-af", "ebur128=peak=true", "-f", "null", "-"]).stderr.toString();
  const tail = log.slice(log.lastIndexOf("Summary:")), num = (re) => Number(tail.match(re)?.[1]);
  return { lufs: num(/I:\s+(-?[\d.]+) LUFS/), lra: num(/LRA:\s+(-?[\d.]+) LU/), truePeak: num(/Peak:\s+(-?[\d.]+) dBFS/) };
};
// (the release's stereo print is a reference at −12; its master is the spatial one, from the stems)
const passes = [];
let makeup = 1;
for (let pass = 0; pass < 5; pass++) {
  limit(makeup); writeWav();
  const got = loudness(WAV);
  passes.push({ makeupDb: dB(makeup), ...got });
  if (Math.abs(got.lufs - TARGET) < .15) break;
  makeup *= 10 ** (1.5 * (TARGET - got.lufs) / 20);   // the limiter gives back about a third of each step
}
execFileSync("ffmpeg", ["-v", "error", "-y", "-i", WAV, "-af", "volume=-1dB", "-c:a", "libmp3lame", "-b:a", "320k", MP3]);
const reduced = Array.from(gr.subarray(0, Math.round(END * STEP * SR))).map((g) => -20 * Math.log10(g)).sort((a, b) => a - b);
const limiter = {
  drive: DRIVE, softKneeShare: +(kneed / sounding).toFixed(3), makeupDb: dB(makeup), passes,
  reductionDb: { mean: +(reduced.reduce((a, b) => a + b, 0) / reduced.length).toFixed(2), median: +reduced[reduced.length >> 1].toFixed(2), p95: +reduced[Math.floor(reduced.length * .95)].toFixed(2), max: +reduced.at(-1).toFixed(2) },
  shareOver1dB: +(reduced.filter((g) => g > 1).length / reduced.length).toFixed(3), shareOver3dB: +(reduced.filter((g) => g > 3).length / reduced.length).toFixed(3),
};
const { lufs, lra, truePeak } = passes.at(-1);
return { levels, placed, timing: timing(), limiter, loudness: { wav: { lufs, lra, truePeak }, mp3: loudness(MP3) } };
}
