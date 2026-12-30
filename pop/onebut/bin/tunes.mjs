#!/usr/bin/env node
// tunes.mjs — the tunes a merry keeps going under its one-button
// games (`merry:tune`), rendered offline as mastered loops in place of the
// few live voices in lib/merry-tune.mjs.
//
//   node pop/onebut/bin/tunes.mjs [meadow|sea|space|spooky|taprax|spell|tale|railrax]
//
// A loop is 16 bars at 120 BPM: 32.000 s, then a tail that only decays, to
// 33.5 s. The runtime starts a new copy every 32 s, so the tail of one lies
// over the head of the next: it is rendered from silence, nothing wrapped,
// and bar 1 beat 1 is sample 0. Bars 1-8 are the A section and 9-16 the B
// (fuller, with a counter-line) over each set's own four chords, which the
// games' cue notes and the announcer's chant are tuned to. The lead is
// merry-tune's, an octave down. Mastered to -17 LUFS and under -3 dBTP,
// with a 3 dB pocket at 3.2 kHz for the voice: nothing limits the game's
// sum after this. Check a render with `check.py` beside this file.

import { spawnSync } from "node:child_process";
import { mkdirSync, writeFileSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { checkFirstSpecies } from "../../lib/counterpoint.mjs";
import { chain, eq, processWav } from "../../lib/master.mjs";
import { SR, TAU, active, band, hz, limit, midi, readWav, room, string, writeWav } from "../lib/synth.mjs";

const HERE = dirname(fileURLToPath(import.meta.url));
const OUT = resolve(HERE, "../out"), LIB = resolve(HERE, "../../../system/public/aesthetic.computer/lib/onebut");
const FFMPEG = process.env.FFMPEG || "ffmpeg";
const BAR = 2, STEP = 0.25, BARS = 16, LOOP = BARS * BAR, LEN = 33.5, LUFS = -17, PEAK = -3;

const at = (bar, step = 0) => bar * BAR + step * STEP; // Steps are eighths.
const row = (s) => s.split(" ").map((n) => (n === "." ? 0 : n));
const bars = (fn) => { for (let b = 0; b < BARS; b++) fn(b, b % 4, b >= 8); };

// 🎼 The scores. `lead` is eight bars of eight steps, played twice; every
// other part is a bar per chord. `counter` is the B section's second line,
// as note:step:length.
const SCORE = {
  // C, A minor, F, G.
  meadow: {
    lead: [
      "e4 . g4 e4 c5 . g4 .", "a4 . c5 a4 e4 . a4 .", "f4 . a4 f4 c5 . a4 g4", "g4 . b4 g4 d5 . b4 .",
      "c5 . g4 e4 g4 . c5 .", "c5 . a4 e4 a4 . c5 .", "a4 . f4 a4 c5 . d5 c5", "b4 . d5 b4 g4 a4 b4 d5",
    ],
    bassA: ["c3 . . c4 g2 . c3 b2", "a2 . . a3 e3 . a2 g2", "f2 . . f3 c3 . f2 a2", "g2 . . g3 d3 . g2 b2"],
    bassB: ["c3 . c3 c4 g2 . c3 b2", "a2 . a2 a3 e3 . a2 g2", "f2 . f2 f3 c3 . f2 a2", "g2 . g2 g3 d3 . g2 b2"],
    pad: ["g3 c4 e4", "a3 c4 e4", "a3 c4 f4", "g3 b3 d4"],
    air: ["g4 c5", "a4 c5", "a4 c5", "g4 b4"],
    strum: ["e3 g3 c4 e4", "e3 a3 c4 e4", "f3 a3 c4 f4", "d3 g3 b3 d4"],
    counter: [
      "e5:0:4 g5:4:4", "e5:0:4 c5:4:2 e5:6:2", "f5:0:4 c5:4:4", "d5:0:4 b4:4:2 d5:6:2",
      "e5:0:4 g5:4:4", "e5:0:2 c5:2:2 e5:4:4", "f5:0:2 g5:2:2 a5:4:3 g5:7:1", "d5:0:4 g5:4:3",
    ],
  },
  // D, B minor, G, A: the tale's walking tune (lib/onebut-tale.mjs), the meadow's band a tone up under its own lead.
  tale: {
    lead: [
      "d4 . f#4 . a4 . f#4 .", "d4 . f#4 . b4 . f#4 .", "d4 . g4 . b4 . g4 e4", "e4 . a4 . c#5 . a4 .",
      "a4 . f#4 d4 f#4 . a4 .", "b4 . f#4 d4 f#4 . b4 .", "g4 . b4 g4 d5 . b4 g4", "a4 . c#5 a4 e4 f#4 a4 c#5",
    ],
    bassA: ["d3 . . d4 a2 . d3 c#3", "b2 . . b3 f#3 . b2 a2", "g2 . . g3 d3 . g2 b2", "a2 . . a3 e3 . a2 c#3"],
    bassB: ["d3 . d3 d4 a2 . d3 c#3", "b2 . b2 b3 f#3 . b2 a2", "g2 . g2 g3 d3 . g2 b2", "a2 . a2 a3 e3 . a2 c#3"],
    pad: ["a3 d4 f#4", "b3 d4 f#4", "b3 d4 g4", "a3 c#4 e4"],
    air: ["a4 d5", "b4 d5", "b4 d5", "a4 c#5"],
    strum: ["f#3 a3 d4 f#4", "f#3 b3 d4 f#4", "g3 b3 d4 g4", "e3 a3 c#4 e4"],
    counter: [
      "f#5:0:4 a5:4:4", "f#5:0:4 d5:4:2 f#5:6:2", "g5:0:4 d5:4:4", "e5:0:4 c#5:4:2 e5:6:2",
      "f#5:0:4 a5:4:4", "f#5:0:2 d5:2:2 f#5:4:4", "g5:0:2 a5:2:2 b5:4:3 a5:7:1", "e5:0:4 a5:4:3",
    ],
  },
  // F, D minor, B flat, C.
  sea: {
    lead: [
      "a4 . c5 . f5 . c5 a4", "a4 . d5 . f5 . d5 a4", "a#4 . d5 . f5 . d5 a#4", "g4 . c5 . e5 . g5 e5",
      "f5 . c5 a4 c5 . f5 .", "f5 . d5 a4 d5 . f5 .", "d5 . a#4 d5 f5 . g5 f5", "e5 . g5 e5 c5 d5 e5 g5",
    ],
    bassA: ["f2 . . c3 . . f3 .", "d2 . . a2 . . d3 .", "a#2 . . f3 . . a#3 .", "c3 . . g2 . . c3 e3"],
    bassB: ["f2 . . c3 . . f3 e3", "d2 . . a2 . . d3 c3", "a#2 . . f3 . . a#3 .", "c3 . . g2 . . c3 e3"],
    pad: ["a3 c4 f4", "a3 d4 f4", "a#3 d4 f4", "g3 c4 e4"],
    air: ["a4 c5", "a4 d5", "a#4 d5", "g4 c5"],
    keys: ["f3 a3 c4 g4", "d3 a3 c4 f4", "a#3 c4 d4 f4", "g3 c4 d4 e4"],
    chime: ["a4", "d5", "d5", "e5"],
    counter: [
      "c4:0:4 f4:4:4", "f4:0:4 a4:4:4", "a#4:0:4 a4:4:2 f4:6:2", "g4:0:4 e4:4:2 g4:6:2",
      "a4:0:4 c5:4:4", "a4:0:4 d5:4:4", "a#4:0:4 d5:4:4", "g4:0:4 c5:4:3",
    ],
  },
  // A minor, F, C, G.
  space: {
    lead: [
      "a4 e4 c5 e4 a4 e4 c5 e5", "a4 f4 c5 f4 a4 f4 c5 f5", "g4 e4 c5 e4 g4 e4 c5 e5", "g4 d4 b4 d4 g4 d4 b4 d5",
      "e5 c5 a4 c5 e5 c5 a4 e4", "f5 c5 a4 c5 f5 c5 a4 f4", "e5 c5 g4 c5 e5 c5 g4 e4", "d5 b4 g4 b4 d5 b4 g4 b4",
    ],
    bassA: ["a2 . a2 a3 . a2 . e3", "f2 . f2 f3 . f2 . c3", "c3 . c3 c4 . c3 . g2", "g2 . g2 g3 . g2 d3 b2"],
    bassB: ["a2 . a2 a3 . a2 e3 a3", "f2 . f2 f3 . f2 c3 f3", "c3 . c3 c4 . c3 g2 g3", "g2 . g2 g3 . g2 d3 b2"],
    pad: ["a3 c4 e4", "a3 c4 f4", "g3 c4 e4", "g3 b3 d4"],
    air: ["a4 e5", "a4 c5", "g4 e5", "g4 d5"],
    arp: ["a3 c4 e4 a4", "a3 c4 f4 a4", "g3 c4 e4 g4", "g3 b3 d4 g4"],
    counter: [
      "e5:0:6 c5:6:2", "a4:0:4 c5:4:4", "e5:0:4 g5:4:4", "d5:0:6 b4:6:2",
      "c5:0:4 e5:4:4", "f5:0:6 e5:6:2", "g5:0:4 e5:4:2 c5:6:2", "b4:0:4 d5:4:3",
    ],
  },
  // D minor, B flat, G minor, A (with its C sharp).
  spooky: {
    lead: [
      "d4 . f4 . a4 . f4 .", "d4 . f4 . a#4 . f4 .", "d4 . g4 . a#4 . g4 .", "c#4 . e4 . a4 . g4 e4",
      "a4 . f4 d4 f4 . a4 .", "a#4 . f4 d4 f4 . a#4 .", "a#4 . g4 d4 g4 . a#4 a4", "a4 g4 e4 c#4 e4 g4 a4 c#5",
    ],
    bassA: ["d3 . . . a2 . . c3", "a#2 . . . f2 . . a2", "g2 . . . d3 . . a#2", "a2 . . . e3 . c#3 ."],
    bassB: ["d3 . . d3 a2 . . c3", "a#2 . . a#2 f2 . . a2", "g2 . . g2 d3 . . a#2", "a2 . . a2 e3 . c#3 ."],
    pad: ["a3 d4 f4", "a#3 d4 f4", "a#3 d4 g4", "a3 c#4 e4"],
    air: ["a4 d5", "a#4 d5", "a#4 d5", "a4 e5"],
    counter: [
      "f5:0:4 e5:4:2 d5:6:2", "d5:0:4 f5:4:4", "g5:0:4 f5:4:2 d5:6:2", "e5:0:4 c#5:4:2 e5:6:2",
      "f5:0:4 a5:4:4", "a#5:0:4 a5:4:2 f5:6:2", "d5:0:3 g5:3:1 a#5:4:4", "a5:0:4 g5:4:2 e5:6:1",
    ],
  },
  // E minor, C, G, D.
  taprax: {
    lead: [
      "b4 . g4 e4 . g4 b4 .", "c5 . g4 e4 . g4 c5 .", "d5 . b4 g4 . b4 d5 .", "d5 . a4 f#4 . a4 d5 e5",
      "e5 . b4 g4 b4 . e5 .", "e5 . c5 g4 c5 . e5 .", "d5 . b4 d5 g5 . d5 b4", "a4 d5 f#5 d5 a4 f#4 a4 d5",
    ],
    bassA: ["e2 . . e2 . . b2 .", "c3 . . c3 . . g2 .", "g2 . . g2 . . d3 .", "d3 . . d3 . . a2 f#2"],
    bassB: ["e2 . . e2 . e3 b2 .", "c3 . . c3 . c4 g2 .", "g2 . . g2 . g3 d3 .", "d3 . . d3 . a2 f#2 a2"],
    pad: ["g3 b3 e4", "g3 c4 e4", "g3 b3 d4", "f#3 a3 d4"],
    air: ["b4 e5", "c5 e5", "b4 d5", "a4 d5"],
    keys: ["e3 g3 b3 d4", "c3 e3 g3 b3", "d3 g3 b3 d4", "d3 f#3 a3 e4"],
    arp: ["e3 g3 b3 e4", "e3 g3 c4 e4", "d3 g3 b3 d4", "d3 f#3 a3 d4"],
    counter: [
      "g5:0:6 b5:6:2", "e5:0:4 g5:4:4", "b5:0:4 a5:4:2 g5:6:2", "f#5:0:6 a5:6:2",
      "g5:0:4 e5:4:4", "c6:0:6 b5:6:2", "b5:0:4 d6:4:4", "a5:0:4 f#5:4:3",
    ],
  },
  // B flat, G minor, E flat, F: the fairground the rail runs through.
  railrax: {
    lead: [
      "d4 . f4 d4 a#4 . f4 d4", "d4 . g4 d4 a#4 . g4 d4", "d#4 . g4 d#4 a#4 . g4 a#4", "c5 . a4 f4 a4 . c5 d#5",
      "d5 . a#4 f4 a#4 . d5 .", "d5 . a#4 g4 a#4 . d5 .", "a#4 . g4 a#4 d#5 . f5 d#5", "c5 a4 f4 a4 c5 d#5 f5 a5",
    ],
    bassA: ["a#2 . . . f2 . . .", "g2 . . . d3 . . .", "d#3 . . . a#2 . . .", "f2 . . . c3 . a2 c3"],
    bassB: ["a#2 . . a#2 f2 . . f2", "g2 . . g2 d3 . . d3", "d#3 . . d#3 a#2 . . a#2", "f2 . . f2 c3 . a2 c3"],
    pad: ["f3 a#3 d4", "g3 a#3 d4", "g3 a#3 d#4", "f3 a3 c4"],
    air: ["f4 a#4", "g4 a#4", "g4 a#4", "f4 a4"],
    counter: [
      "d5:0:4 f5:4:4", "d5:0:4 a#4:4:2 d5:6:2", "d#5:0:4 a#4:4:4", "c5:0:4 a4:4:2 c5:6:2",
      "d5:0:4 f5:4:4", "d5:0:2 a#4:2:2 d5:4:4", "d#5:0:2 f5:2:2 g5:4:3 f5:7:1", "c5:0:4 f5:4:3",
    ],
  },
  // G, E minor, C, D.
  spell: {
    lead: [
      "g4 b4 d5 . b4 . g4 .", "g4 b4 e5 . b4 . g4 .", "e4 g4 c5 . g4 . e4 g4", "f#4 a4 d5 . a4 f#4 a4 .",
      "d5 . b4 g4 b4 . d5 .", "e5 . b4 g4 b4 . e5 .", "c5 e5 g5 . e5 . c5 e5", "d5 c5 a4 f#4 a4 c5 d5 f#5",
    ],
    bassA: ["g2 . . d3 g2 . b2 d3", "e2 . . b2 e2 . g2 b2", "c3 . . g2 c3 . e3 g3", "d3 . . a2 d3 . f#2 a2"],
    bassB: ["g2 . g2 d3 g2 . b2 d3", "e2 . e2 b2 e2 . g2 b2", "c3 . c3 g2 c3 . e3 g3", "d3 . d3 a2 d3 . f#2 a2"],
    pad: ["g3 b3 d4", "g3 b3 e4", "g3 c4 e4", "f#3 a3 d4"],
    air: ["b4 d5", "b4 e5", "c5 e5", "a4 d5"],
    strum: ["d3 g3 b3 d4", "e3 g3 b3 e4", "e3 g3 c4 e4", "d3 f#3 a3 d4"],
    counter: [
      "b5:0:4 d6:4:4", "g5:0:4 b5:4:2 g5:6:2", "e5:0:4 g5:4:4", "f#5:0:4 a5:4:2 f#5:6:2",
      "b5:0:4 g5:4:4", "g5:0:2 b5:2:2 e6:4:4", "e6:0:2 d6:2:2 c6:4:3 e6:7:1", "d6:0:4 a5:4:3",
    ],
  },
};
for (const S of Object.values(SCORE))
  for (const [k, v] of Object.entries(S)) S[k] = v.map(k === "counter" ? (b) => b.split(" ").map((n) => n.split(":")) : row);

// 🎻 Timbres, as partial tables: [ratio, amp, ring time]. No ring = held.
const harmonics = (n, roll) => Array.from({ length: n }, (_, i) => [i + 1, (i + 1) ** -roll]);
const STRINGS = harmonics(14, 1.3), SAW = harmonics(16, 1.25);
const GLASS = [[1, 1], [2, 0.08], [3, 0.3], [4, 0.04], [5, 0.14], [6, 0.02], [7, 0.07], [9, 0.03]];
const ORGAN = [[0.5, 0.4], [1, 1], [2, 0.6], [3, 0.35], [4, 0.22], [6, 0.1], [8, 0.06]];
const GHOST = [[1, 1], [2, 0.3], [3, 0.1]], AIR = [[1, 1], [2, 0.25], [3, 0.08]];
const UPRIGHT = [[1, 1, 0.6], [2, 0.55, 0.28], [3, 0.3, 0.16], [4, 0.15, 0.1], [5, 0.08, 0.08]];
const ROUND = [[1, 1], [2, 0.3, 0.5], [3, 0.1, 0.25]];
const PULSE = [[1, 1], [2, 0.25, 0.12], [3, 0.4, 0.1], [5, 0.15, 0.06], [7, 0.06, 0.04]];
const BASSOON = [[1, 1], [2, 0.6, 0.3], [3, 0.45, 0.2], [4, 0.2, 0.12], [5, 0.12, 0.1], [6, 0.06, 0.08]];
const SAWPLUCK = [[1, 1, 0.25], [2, 0.5, 0.12], [3, 0.33, 0.08], [4, 0.25, 0.06], [5, 0.2, 0.05], [6, 0.16, 0.04]];
const marimba = (f) => ({ parts: [[1, 1, 0.5 * (330 / f) ** 0.5], [3.98, 0.4, 0.1], [9.8, 0.1, 0.03]], atk: 0.0025 });
const DROP = { parts: [[1, 1, 0.38], [2, 0.12, 0.2], [3, 0.04, 0.1]], bend: -0.06, bendTau: 0.025, atk: 0.008, vib: 0.004 };
const BLIP = { parts: [[1, 1], [3, 0.3], [5, 0.08], [7, 0.03]], gate: 0.075, rel: 0.045, atk: 0.003, bend: 0.03, bendTau: 0.008, top: 4500 };

// A lead note is accented on the beat, and no two are struck quite alike.
const lead = (B, S, fn) => bars((b, c, lift) => S.lead[b % 8].forEach((n, s) => n && fn(at(b, s), n, (s % 4 ? 0.85 : 1) * (0.94 + 0.12 * B.rng()), lift, c, s)));
// `gap` is the eighths until the bar's next bass note.
const bass = (S, fn) => bars((b, c, lift) => {
  const r = S[lift ? "bassB" : "bassA"][c];
  r.forEach((n, s) => {
    if (!n) return;
    let gap = 1;
    while (s + gap < 8 && !r[s + gap]) gap++;
    fn(at(b, s), n, gap, s);
  });
});
const counter = (S) => S.counter.flatMap((bar, i) => bar.map(([n, s, l]) => [at(8 + i, +s), l * STEP * 0.94, n]));
// The harmony a lead note gets in the B section: the chord tone a third or more below it.
function below(note, chord) {
  const pcs = new Set(chord.map((n) => midi(n) % 12));
  for (let m = midi(note) - 3; ; m--) if (pcs.has(m % 12)) return m;
}

// 🌼 Meadow: a marimba over a strummed guitar and a walking upright, a
// brushed backbeat and a shaker. B adds a second marimba a chord tone
// below, a glockenspiel on the beats, a whistle above and a tambourine.
function meadow(B, S) {
  const K = { to: 49 }, shake = { f: 7500, q: 1.2, hp: 5000, atk: 0.012, tau: 0.035, pan: 0.3 };
  const strum = (t, chord, up) => (up ? chord.slice(-3).reverse() : chord).forEach((n, i) =>
    B.tone("comp", t + i * 0.013, hz(n), { parts: string(hz(n), { tau: 0.45 }), gate: up ? 0.09 : 0.16, rel: 0.06, atk: 0.002, gain: up ? 0.6 : 1, pan: -0.35 + i * 0.1 }));
  bars((b, c, lift) => {
    B.kick(at(b), K);
    B.kick(at(b, 4), { ...K, gain: 0.9 });
    if (lift && b % 2 && b < 15) B.kick(at(b, 7), { ...K, gain: 0.5, tau: 0.12, hole: 0.5 });
    for (const s of [2, 6]) B.snare("snare", at(b, s), { brush: true, gain: lift ? 1 : 0.8 });
    if (lift) {
      for (let s = 0; s < 16; s++) B.hiss("hats", at(b, s / 2 + (s % 2) * 0.04), { ...shake, gain: [0.55, 0.3, 1, 0.4][s % 4] });
      for (const s of [2, 6]) for (const d of [0, 0.03]) B.hiss("hats", at(b, s) + d, { f: 9500, q: 2.5, atk: 0.002, tau: 0.07, gain: 0.7, pan: -0.35 });
    } else for (let s = 0; s < 8; s++) B.hiss("hats", at(b, s), { ...shake, gain: s % 2 ? 1 : 0.5 });
    for (const s of lift ? [1, 2, 3, 5, 6, 7] : [2, 3, 6]) strum(at(b, s), S.strum[c], s % 4 !== 2);
    for (const n of S.pad[c]) B.pad("pad", at(b), BAR, hz(n), { parts: STRINGS, cents: 8, atk: 0.18 });
    if (lift) for (const n of S.air[c]) B.pad("pad", at(b), BAR, hz(n), { parts: AIR, cents: 6, atk: 0.3, gain: 0.3 });
  });
  bass(S, (t, n, gap, s) => B.tone("bass", t, hz(n), { parts: UPRIGHT, gate: Math.min(gap, 1.5) * STEP * 0.9, atk: 0.006, drive: 1.3, gain: s === 2 ? 0.6 : 1 }));
  lead(B, S, (t, n, v, lift, c, s) => {
    const h = hz(below(n, S.pad[c]));
    B.tone("lead", t, hz(n), { ...marimba(hz(n)), gain: v });
    if (!lift) return;
    B.tone("harm", t, h, { ...marimba(h), gain: v, pan: -0.45 });
    if (s % 4 === 0) B.bell("bells", t, n, { ring: 0.45, pan: 0.4 });
  });
  ["g4", "b4"].forEach((n, i) => B.tone("lead", at(11, 7 + i / 2), hz(n), { ...marimba(hz(n)), gain: 0.6 + i * 0.15 })); // A pickup into bar 13.
  B.line("counter", counter(S), { parts: [[1, 1], [2, 0.12], [3, 0.04]], glide: 0.035, atk: 0.07 });
  ["g2", "b2", "d3", "g3"].forEach((n, i) => B.tom("fills", at(7, 6 + i / 2), hz(n), { gain: 0.6 + i * 0.13, pan: -0.4 + i * 0.25 }));
  for (let i = 0; i < 4; i++) B.snare("fills", at(15, 6 + i / 2), { brush: true, gain: 0.45 + i * 0.17 });
  ["d3", "g3"].forEach((n, i) => B.tom("fills", at(15, 7 + i / 2), hz(n), { gain: 0.8 + i * 0.2, pan: i ? 0.3 : -0.3 }));
  for (const [t, dur] of [[at(8), 1.5], [LOOP, 2]]) B.swell("fx", t, dur, { gain: 0.8 });
  for (const t of [0, at(8)]) B.crash("fx", t);
}

// 🌊 Sea: round sine drops that bloop up into pitch, over an electric
// piano and a bass in a slow 3+3+2, a pad that pulses in eighths, surf,
// and tuned bubbles. B adds a harmony, a sung line inside the chords,
// glass chimes and more bubbles.
function sea(B, S) {
  const K = { to: 43.65, from: 130, tau: 0.24 }, wave = (t) => 1 - 0.3 * (0.5 - 0.5 * Math.cos((TAU * t) / STEP));
  bars((b, c, lift) => {
    B.kick(at(b), K);
    B.kick(at(b, 4), { ...K, gain: 0.85 });
    for (const s of lift ? [2, 6] : [6]) { // A plop where a snare would be.
      B.bubble("snare", at(b, s), 330, { rise: 1.5 });
      B.hiss("snare", at(b, s), { f: 6000, q: 0.8, hp: 3000, atk: 0.004, tau: 0.05, gain: 0.3 });
    }
    for (let s = 0; s < (lift ? 16 : 8); s++) {
      const e = lift ? s / 2 : s, off = e % 1 ? 0.3 : e % 2 ? 1 : 0.55;
      B.hiss("hats", at(b, e), { f: 6500, q: 0.9, hp: 4500, atk: 0.025, tau: 0.04, gain: off, pan: -0.25 });
    }
    if (b % 2 === 0) for (const pan of [-0.7, 0.7]) B.hiss("fx", at(b, 2), { f: 1500, q: 0.4, hp: 600, atk: 1.6, tau: 0.7, pan }); // Surf.
    [[0, 0.7], [3, 0.6], [6, 0.45]].forEach(([s, gate], k) => S.keys[c].forEach((n, i) =>
      B.keys("comp", at(b, s) + i * 0.009, hz(n), { gate, gain: k ? 0.75 : 1, pan: [-0.5, 0.2, -0.2, 0.5][i], index: 1.2 })));
    for (const n of S.pad[c]) B.pad("pad", at(b), BAR, hz(n), { parts: GLASS, cents: 6, atk: 0.3, rel: 0.35, pulse: wave });
    if (lift) for (const n of S.air[c]) B.pad("pad", at(b), BAR, hz(n), { parts: AIR, cents: 5, atk: 0.4, gain: 0.45, pulse: wave });
    (lift ? [1.5, 3.5, 5.5, 7.5] : [1.5, 5.5]).forEach((s, i) =>
      B.bubble("bubbles", at(b, s), hz(midi(S.pad[c][(b + i) % 3]) + 24), { rise: 0.6, pan: i % 2 ? 0.6 : -0.6 }));
    if (lift || b % 2 === 0) B.bell("bells", at(b), S.chime[c][0], { geometry: "glass", material: "silver", ring: 0.9, pan: 0.45 });
  });
  bass(S, (t, n, gap) => B.tone("bass", t, hz(n), { parts: ROUND, gate: gap * STEP * 0.95, rel: 0.09, atk: 0.02, drive: 1.1 }));
  lead(B, S, (t, n, v, lift, c) => {
    B.tone("lead", t, hz(n), { ...DROP, gain: v });
    if (lift) B.tone("harm", t, hz(below(n, S.pad[c])), { ...DROP, gain: v, pan: -0.45 });
  });
  B.line("counter", counter(S), { parts: [[1, 1], [2, 0.4], [3, 0.15], [4, 0.06]], glide: 0.09, atk: 0.15, vib: 0.004, vibHz: 4.6, pan: 0.2 });
  ["c5", "d5", "e5", "g5", "a5", "c6", "d6", "e6"].forEach((n, i) => B.bubble("fills", at(7, 4 + i / 2), hz(n), { rise: 0.8, gain: 0.5 + i * 0.1, pan: -0.7 + i * 0.2 }));
  ["g3", "c4", "e4", "g4", "c5", "e5", "g5", "c6"].forEach((n, i) => B.keys("fills", at(15, 4 + i / 2), hz(n), { gate: 0.3, gain: 0.35 + i * 0.07, pan: -0.7 + i * 0.2 }));
  ["c3", "g2"].forEach((n, i) => B.tom("fills", at(15, 6 + i), hz(n), { gain: 0.8, tau: 0.2, pan: i ? 0.3 : -0.3 }));
  for (const [t, dur] of [[at(8), 1.5], [LOOP, 2]]) B.swell("fx", t, dur, { from: 500, to: 3500, gain: 0.8 });
  for (const t of [0, at(8)]) B.crash("fx", t, { f: 4500, tau: 0.9, gain: 0.8 });
}

// 🚀 Space: a soft square blip on every eighth with its echoes, a low
// sixteenth arpeggio from ear to ear, a pulsing bass and offbeat hats. B
// runs the hats in sixteenths and adds a slow detuned lead above, an
// octave in the arpeggio and glass twinkles.
function space(B, S) {
  const K = { to: 55, from: 160, tau: 0.18 }, hat = { f: 9000, q: 1.5, hp: 6000, pan: 0.25 }, ORDER = [0, 1, 2, 3, 2, 1, 2, 3];
  bars((b, c, lift) => {
    B.kick(at(b), K);
    B.kick(at(b, 4), { ...K, gain: 0.9 });
    if (lift && b % 2 && b < 15) B.kick(at(b, 7), { ...K, gain: 0.5, tau: 0.11, hole: 0.5 });
    for (const s of [2, 6]) B.snare("snare", at(b, s), { body: 210, snap: 5000, tau: 0.07, gain: lift ? 1 : 0.8 });
    if (lift) {
      for (let s = 0; s < 16; s++) B.hiss("hats", at(b, s / 2), { ...hat, tau: s % 4 === 2 ? 0.03 : 0.018, gain: [0.45, 0.3, 1, 0.35][s % 4] });
      B.hiss("hats", at(b, 7), { f: 8000, q: 1, hp: 5500, tau: 0.11, gain: 0.7, pan: -0.3 });
    } else for (const s of [1, 3, 5, 7]) B.hiss("hats", at(b, s), { ...hat, tau: 0.025 });
    for (let s = 0; s < 16; s++) {
      const f = hz(midi(S.arp[c][ORDER[s % 8]]) + (lift && s % 4 === 3 ? 12 : 0));
      B.tone("arp", at(b, s / 2), f, { parts: SAWPLUCK, gate: 0.05, top: 4000, gain: (lift ? 1 : 0.6) * (s % 2 ? 0.7 : 1), pan: s % 2 ? 0.6 : -0.6 });
    }
    for (const n of S.pad[c]) B.pad("pad", at(b), BAR, hz(n), { parts: SAW, cents: 10, atk: 0.25, rel: 0.35, shimmer: 0.6 });
    if (lift) for (const n of S.air[c]) B.pad("pad", at(b), BAR, hz(n), { parts: AIR, cents: 8, atk: 0.4, gain: 0.3 });
    const star = (s, k, pan) => B.bell("bells", at(b, s), midi(S.arp[c][k % 4]) + 24, { geometry: "glass", ring: 0.5, pan });
    if (lift) { star(1.5, b, -0.7); star(5.5, b + 2, 0.7); } else if (b % 2 === 0) star(5, b / 2, 0.6);
  });
  bass(S, (t, n) => B.tone("bass", t, hz(n), { parts: PULSE, gate: 0.17, atk: 0.004, drive: 1.5 }));
  lead(B, S, (t, n, v, lift, c, s) => {
    B.tone("lead", t, hz(n), { ...BLIP, gain: v, pan: s % 2 ? 0.15 : -0.15 });
    for (const [d, gain, pan] of [[0.375, 1, -0.55], [0.75, 0.45, 0.55]]) if (t + d < LOOP) B.tone("echo", t + d, hz(n), { ...BLIP, gain: gain * v, pan });
  });
  for (const cents of [-6, 6]) B.line("counter", counter(S), { parts: harmonics(6, 1.4), glide: 0.05, atk: 0.1, vib: 0.004, cents, pan: cents / 12 });
  for (const [s, pan] of [[6, -0.4], [7, 0.4]]) B.tone("fills", at(7, s), 300, { parts: [[1, 1, 0.12]], bend: 5, bendTau: 0.04, atk: 0.004, pan }); // Pew, pew.
  ["g3", "b3", "d4", "g4", "b4", "d5", "g5", "b5"].forEach((n, i) => B.tone("fills", at(15, 4 + i / 2), hz(n), { parts: SAWPLUCK, gate: 0.09, top: 4000, gain: 0.4 + i * 0.07, pan: -0.7 + i * 0.2 }));
  ["d3", "g2"].forEach((n, i) => B.tom("fills", at(15, 6 + i), hz(n), { gain: 0.8, pan: i ? 0.3 : -0.3 }));
  for (const [t, dur] of [[at(8), 1.5], [LOOP, 2]]) B.swell("fx", t, dur, { from: 800, to: 6000, gain: 0.8 });
  for (const t of [0, at(8)]) B.crash("fx", t, { f: 6000, tau: 0.6 });
}

// 👻 Spooky: a pizzicato tiptoe over a staccato bassoon, an organ that
// answers on 2 and 4 through a slow Leslie, a snap and a tick-tock. B
// opens the organ, doubles the tiptoe on a celesta and brings a theremin
// in above, swooping up through the last bar of A. A bell tolls on D.
function spooky(B, S) {
  const K = { to: 55, from: 140, tau: 0.2, hole: 0.85 }, leslie = (t) => 1 - 0.14 * (0.5 + 0.5 * Math.sin(TAU * 6.1 * t));
  bars((b, c, lift) => {
    B.kick(at(b), K);
    B.kick(at(b, 4), { ...K, gain: 0.9 });
    for (const s of [2, 6]) {
      B.block("snare", at(b, s), 1150);
      B.hiss("snare", at(b, s), { f: 4800, q: 1, hp: 2500, tau: 0.03, gain: 0.5 });
      if (lift) B.snare("snare", at(b, s), { brush: true, gain: 0.45 });
    }
    for (const s of lift ? [1, 3, 5, 7] : [3, 7]) B.block("ticks", at(b, s), s % 4 === 3 ? 520 : 640, { pan: s % 4 === 3 ? 0.4 : -0.4 });
    if (lift) for (let s = 0; s < 8; s++) B.hiss("hats", at(b, s), { f: 7000, q: 1.2, hp: 5000, atk: 0.012, tau: 0.03, gain: s % 2 ? 1 : 0.5, pan: 0.3 });
    for (const s of lift ? [2, 5, 6] : [2, 6]) S.pad[c].forEach((n, i) =>
      B.tone("comp", at(b, s), hz(n), { parts: ORGAN, gate: 0.1, atk: 0.008, top: 4500, gain: s === 5 ? 0.55 : 1, pan: -0.3 + i * 0.3 }));
    for (const n of S.pad[c]) B.pad("pad", at(b), BAR, hz(n), { parts: lift ? ORGAN : GHOST, cents: 4, atk: 0.12, rel: 0.25, gain: lift ? 1 : 0.8, pulse: leslie });
    if (lift) for (const n of S.air[c]) B.pad("pad", at(b), BAR, hz(n), { parts: GHOST, cents: 5, atk: 0.4, gain: 0.25, pulse: leslie });
  });
  bass(S, (t, n, gap, s) => B.tone("bass", t, hz(n), { parts: BASSOON, gate: 0.2, rel: 0.06, atk: 0.015, drive: 1.2, gain: s === 3 ? 0.6 : 1 }));
  lead(B, S, (t, n, v, lift) => {
    B.tone("lead", t, hz(n), { parts: string(hz(n), { pos: 0.3, roll: 1.5, tau: 0.3, damp: 0.6 }), atk: 0.002, gate: 0.22, rel: 0.09, gain: v });
    if (lift) B.bell("bells", t, n, { material: "silver", ring: 0.35, pan: 0.35 });
  });
  const swoop = [[at(7, 4), 0.4, "a4"], [at(7, 4) + 0.4, 0.58, "e5", 0.2]];
  B.line("counter", [...swoop, ...counter(S)], { parts: [[1, 1], [2, 0.18], [3, 0.06]], glide: 0.11, atk: 0.12, vib: 0.012, vibHz: 5.8, pan: -0.15 });
  for (const [t, gain] of [[0, 0.6], [at(8), 1]]) B.bell("toll", t, "d4", { geometry: "tubular", material: "bronze", ring: 1.4, gain });
  for (let i = 0; i < 8; i++) B.tom("fills", at(7, 4 + i / 2), 110, { gain: 0.3 + i * 0.1, tau: 0.22, pan: i % 2 ? 0.2 : -0.2 }); // A timpani roll on A.
  for (let i = 0; i < 4; i++) B.tom("fills", at(15, 6 + i / 2), 110, { gain: 0.5 + i * 0.17, tau: 0.22, pan: i % 2 ? 0.2 : -0.2 });
  for (const [t, dur] of [[at(8), 1.5], [LOOP, 2]]) B.swell("fx", t, dur, { from: 300, to: 1800, gain: 0.8 }); // Wind.
  for (const t of [0, at(8)]) B.crash("fx", t, { f: 3800, tau: 0.8, gain: 0.6 });
}

// 🧊 Taprax: a glass bar that falls through each chord, its two echoes
// going off to the sides, over a held sub and a half-time beat: the kick
// on 1 and before 3, a clap on 3. An electric piano answers off the beat
// and a wide pad opens through each bar. B runs the hats in sixteenths and
// adds a plucked arpeggio from ear to ear and a slow line above.
function taprax(B, S) {
  const K = { to: 41.2, from: 150, tau: 0.22 }, hat = { f: 8500, q: 1.4, hp: 6000, pan: -0.2 };
  const open = (t) => 0.55 + 0.45 * Math.min(1, ((t % BAR) / BAR) * 1.6), bar = (f) => ({ parts: [[1, 1, 0.42 * (440 / f) ** 0.4], [2.76, 0.3, 0.16], [5.4, 0.12, 0.07]], atk: 0.002 });
  bars((b, c, lift) => {
    B.kick(at(b), K);
    B.kick(at(b, 3), { ...K, gain: 0.8 });
    if (lift && b < 15) B.kick(at(b, 6), { ...K, gain: 0.55, tau: 0.12, hole: 0.5 });
    B.snare("snare", at(b, 4), { body: 190, snap: 4200, tau: 0.09 });
    for (const d of [0, 0.012, 0.027]) B.hiss("snare", at(b, 4) + d, { f: 2400, q: 1.1, hp: 1200, tau: 0.05, gain: 0.5 }); // A clap on it.
    for (let s = 0; s < (lift ? 16 : 8); s++) {
      const e = lift ? s / 2 : s;
      B.hiss("hats", at(b, e), { ...hat, tau: e % 2 === 1 ? 0.04 : 0.016, gain: e % 1 ? 0.3 : e % 2 ? 1 : 0.5 });
    }
    for (const [s, gate] of lift ? [[1, 0.3], [5, 0.3], [7, 0.2]] : [[1, 0.3], [5, 0.3]]) S.keys[c].forEach((n, i) =>
      B.keys("comp", at(b, s) + i * 0.008, hz(n), { gate, pan: [-0.5, 0.2, -0.2, 0.5][i], index: 1.4 }));
    for (const n of S.pad[c]) B.pad("pad", at(b), BAR, hz(n), { parts: SAW, cents: 9, atk: 0.3, rel: 0.35, pulse: open });
    if (lift) for (const n of S.air[c]) B.pad("pad", at(b), BAR, hz(n), { parts: AIR, cents: 7, atk: 0.4, gain: 0.35 });
    if (lift) for (let s = 0; s < 16; s++)
      B.tone("arp", at(b, s / 2), hz(S.arp[c][[0, 1, 2, 3, 2, 1][s % 6]]), { parts: SAWPLUCK, gate: 0.05, top: 3600, gain: s % 2 ? 0.7 : 1, pan: s % 2 ? 0.6 : -0.6 });
  });
  bass(S, (t, n, gap) => B.tone("bass", t, hz(n), { parts: ROUND, gate: gap * STEP * 0.95, rel: 0.08, atk: 0.012, drive: 1.3 }));
  lead(B, S, (t, n, v, lift) => {
    B.tone("lead", t, hz(n), { ...bar(hz(n)), gain: v });
    for (const [d, gain, pan] of [[0.375, 1, -0.6], [0.75, 0.45, 0.6]]) if (t + d < LOOP) B.tone("echo", t + d, hz(n), { ...bar(hz(n)), gain: gain * v, pan });
    if (lift) B.tone("harm", t, hz(midi(n) + 12), { ...bar(hz(n) * 2), gain: v * 0.6, pan: 0.4 });
  });
  B.line("counter", counter(S), { parts: [[1, 1], [2, 0.3], [3, 0.1]], glide: 0.07, atk: 0.12, vib: 0.005, vibHz: 5, pan: -0.2 });
  ["e3", "b2", "g2", "e2"].forEach((n, i) => B.tom("fills", at(7, 6 + i / 2), hz(n), { gain: 0.6 + i * 0.13, tau: 0.2, pan: 0.4 - i * 0.25 }));
  ["d3", "f#3", "a3", "d4", "f#4", "a4", "d5", "f#5"].forEach((n, i) => B.tone("fills", at(15, 4 + i / 2), hz(n), { ...bar(hz(n)), gain: 0.4 + i * 0.07, pan: -0.7 + i * 0.2 }));
  for (const [t, dur] of [[at(8), 1.5], [LOOP, 2]]) B.swell("fx", t, dur, { from: 600, to: 5000, gain: 0.8 });
  for (const t of [0, at(8)]) B.crash("fx", t, { f: 5200, tau: 0.8, gain: 0.7 });
}

// 🔤 Spell: a toy piano skipping up each chord, over a plucked upright and a
// ukulele strummed off the beat, with a woodblock tick-tock, claps on 2 and
// 4 and a triangle. B doubles the toy piano an octave up, sets a glockenspiel
// on the beats and brings a whistled line in above.
function spell(B, S) {
  const K = { to: 49, from: 150, tau: 0.16 }, toy = (f) => ({ parts: [[1, 1, 0.32 * (523 / f) ** 0.4], [3, 0.22, 0.1], [6.3, 0.1, 0.04]], atk: 0.002 });
  const strum = (t, chord, up) => (up ? chord.slice(-3).reverse() : chord).forEach((n, i) =>
    B.tone("comp", t + i * 0.011, hz(midi(n) + 12), { parts: string(hz(midi(n) + 12), { tau: 0.3 }), gate: up ? 0.08 : 0.13, rel: 0.05, atk: 0.002, gain: up ? 0.6 : 1, pan: -0.3 + i * 0.12 }));
  bars((b, c, lift) => {
    B.kick(at(b), K);
    B.kick(at(b, 4), { ...K, gain: 0.85 });
    for (const s of [2, 6]) for (const d of [0, 0.011, 0.024]) B.hiss("snare", at(b, s) + d, { f: 2300, q: 1.1, hp: 1100, tau: 0.045, gain: lift ? 0.8 : 0.6 }); // Claps.
    for (let s = 0; s < 8; s++) B.block("ticks", at(b, s), s % 2 ? 620 : 830, { gain: s % 4 === 0 ? 1 : 0.6, pan: s % 2 ? 0.35 : -0.35 });
    if (lift) for (let s = 0; s < 16; s++) B.hiss("hats", at(b, s / 2), { f: 8000, q: 1.3, hp: 5500, atk: 0.008, tau: 0.03, gain: [0.5, 0.3, 1, 0.35][s % 4], pan: 0.25 });
    for (const s of lift ? [1, 3, 5, 6, 7] : [1, 3, 5, 7]) strum(at(b, s), S.strum[c], s % 4 === 3);
    for (const n of S.pad[c]) B.pad("pad", at(b), BAR, hz(n), { parts: STRINGS, cents: 7, atk: 0.2, gain: 0.8 });
    if (lift) for (const n of S.air[c]) B.pad("pad", at(b), BAR, hz(n), { parts: AIR, cents: 6, atk: 0.3, gain: 0.3 });
    if (lift || b % 2 === 0) B.bell("bells", at(b, 4), midi(S.air[c][1]) + 12, { geometry: "glass", ring: 0.5, pan: 0.5, gain: 0.7 }); // The triangle.
  });
  bass(S, (t, n, gap, s) => B.tone("bass", t, hz(n), { parts: UPRIGHT, gate: Math.min(gap, 1.5) * STEP * 0.9, atk: 0.006, drive: 1.3, gain: s % 4 ? 0.7 : 1 }));
  lead(B, S, (t, n, v, lift, c, s) => {
    B.tone("lead", t, hz(n), { ...toy(hz(n)), gain: v });
    if (!lift) return;
    B.tone("harm", t, hz(n) * 2, { ...toy(hz(n) * 2), gain: v * 0.7, pan: -0.4 });
    if (s % 4 === 0) B.bell("bells", t, n, { ring: 0.4, pan: 0.4 });
  });
  B.line("counter", counter(S), { parts: [[1, 1], [2, 0.12], [3, 0.04]], glide: 0.03, atk: 0.06, vib: 0.004, vibHz: 5.5 });
  ["d4", "g4", "b4", "d5"].forEach((n, i) => B.tone("fills", at(7, 6 + i / 2), hz(n), { ...toy(hz(n)), gain: 0.6 + i * 0.13, pan: -0.4 + i * 0.25 }));
  for (let i = 0; i < 4; i++) B.block("fills", at(15, 6 + i / 2), 700 + i * 120, { gain: 0.6 + i * 0.13 });
  for (const [t, dur] of [[at(8), 1.5], [LOOP, 2]]) B.swell("fx", t, dur, { gain: 0.7 });
  for (const t of [0, at(8)]) B.crash("fx", t, { gain: 0.8 });
}

// 🎡 Railrax: a fairground organ. A steam calliope pipes the tune over a
// tuba that goes oom and an organ that goes pah, with a marching snare and
// a bass drum on the beat. B doubles the pipes a chord tone below, sets a
// glockenspiel on the beats, runs a shaker in sixteenths and brings a
// piccolo line in above.
function railrax(B, S) {
  const K = { to: 46.25, from: 140, tau: 0.17 }, PIPE = [[1, 1], [2, 0.45], [3, 0.2], [4, 0.08], [6, 0.03]];
  const pipe = (v, pan = 0) => ({ parts: PIPE, gate: 0.17, rel: 0.05, atk: 0.012, vib: 0.005, vibHz: 6, bend: -0.02, bendTau: 0.02, gain: v, pan });
  bars((b, c, lift) => {
    B.kick(at(b), K);
    B.kick(at(b, 4), { ...K, gain: 0.9 });
    for (const s of [2, 6]) B.snare("snare", at(b, s), { body: 230, snap: 5200, tau: 0.06, gain: lift ? 1 : 0.8 });
    if (b % 2) for (const [s, gain] of [[7, 0.5], [7.5, 0.65]]) B.snare("snare", at(b, s), { body: 230, snap: 5200, tau: 0.04, gain }); // A drag into the next bar.
    for (const s of lift ? [1, 2, 3, 5, 6, 7] : [2, 6]) S.pad[c].forEach((n, i) => // Pah.
      B.tone("comp", at(b, s), hz(n), { parts: ORGAN, gate: s % 2 ? 0.07 : 0.11, atk: 0.006, top: 4500, gain: s % 4 === 2 ? 1 : 0.55, pan: -0.3 + i * 0.3 }));
    if (lift) for (let s = 0; s < 16; s++) B.hiss("hats", at(b, s / 2), { f: 7800, q: 1.2, hp: 5200, atk: 0.01, tau: 0.03, gain: [0.5, 0.3, 1, 0.35][s % 4], pan: 0.3 });
    else for (const s of [1, 3, 5, 7]) B.hiss("hats", at(b, s), { f: 8200, q: 1.4, hp: 6000, tau: 0.02, pan: 0.3 });
    for (const n of S.pad[c]) B.pad("pad", at(b), BAR, hz(n), { parts: GHOST, cents: 5, atk: 0.15, rel: 0.3, gain: 0.8 });
    if (lift) for (const n of S.air[c]) B.pad("pad", at(b), BAR, hz(n), { parts: AIR, cents: 6, atk: 0.3, gain: 0.3 });
  });
  bass(S, (t, n, gap, s) => B.tone("bass", t, hz(n), { parts: BASSOON, gate: Math.min(gap, 2) * STEP * 0.8, rel: 0.07, atk: 0.02, drive: 1.3, gain: s % 4 ? 0.7 : 1 })); // Oom.
  lead(B, S, (t, n, v, lift, c, s) => {
    B.tone("lead", t, hz(n), pipe(v));
    B.hiss("lead", t, { f: 3000, q: 0.8, hp: 1500, atk: 0.002, tau: 0.02, gain: 0.12 * v }); // The steam a pipe opens on.
    if (!lift) return;
    B.tone("harm", t, hz(below(n, S.pad[c])), pipe(v, -0.4));
    if (s % 4 === 0) B.bell("bells", t, midi(n) + 12, { ring: 0.4, pan: 0.4 });
  });
  B.line("counter", counter(S), { parts: [[1, 1], [2, 0.2], [3, 0.05]], glide: 0.03, atk: 0.05, vib: 0.005, vibHz: 6, pan: 0.2 });
  for (let i = 0; i < 8; i++) B.snare("fills", at(7, 4 + i / 2), { body: 230, snap: 5200, tau: 0.04, gain: 0.3 + i * 0.09 }); // A roll into B.
  ["f3", "a3", "c4", "d#4", "f4", "a4", "c5", "f5"].forEach((n, i) => B.tone("fills", at(15, 4 + i / 2), hz(n), pipe(0.4 + i * 0.07, -0.7 + i * 0.2)));
  for (const [t, dur] of [[at(8), 1.5], [LOOP, 2]]) B.swell("fx", t, dur, { gain: 0.7 });
  for (const t of [0, at(8)]) B.crash("fx", t, { gain: 0.8 });
}

// 🎚️ The mix, by numbers: `db` is the level a layer sits at while it sounds
// (see `active`), `duck` how far the kick's hole pulls it down, `send` how
// much of it goes to the room. Only the kick, drums and bass are driven.
// A set's `wet` is how many dB under the dry mix its room comes back.
const MIX = {
  kick: { db: -16 }, snare: { db: -25, send: 0.15 }, hats: { db: -34 }, bass: { db: -20, duck: 0.75 },
  pad: { db: -26, duck: 0.6, send: 0.2 }, comp: { db: -27, duck: 0.45, send: 0.2 },
  lead: { db: -19, duck: 0.2, send: 0.22 }, harm: { db: -26, duck: 0.2, send: 0.3 },
  counter: { db: -27, duck: 0.3, send: 0.4 }, bells: { db: -28, send: 0.5 },
  fills: { db: -23, send: 0.2 }, fx: { db: -31, send: 0.3 },
};
const SETS = {
  meadow: { play: meadow, room: { rt: 0.9 }, wet: 15, mix: { comp: { db: -25, duck: 0.45, send: 0.2 } } },
  tale: { play: meadow, room: { rt: 1.2 }, wet: 17, mix: { comp: { db: -26, duck: 0.45, send: 0.25 } } },
  sea: { play: sea, room: { rt: 1.8, damp: 0.45 }, wet: 12, mix: { bubbles: { db: -31, send: 0.5 }, pad: { db: -25, duck: 0.6, send: 0.25 }, counter: { db: -25, duck: 0.3, send: 0.4 }, harm: { db: -24.5, duck: 0.2, send: 0.3 } } },
  space: { play: space, room: { rt: 1.6, damp: 0.25 }, wet: 13, mix: { arp: { db: -28, duck: 0.45, send: 0.25 }, echo: { db: -29, duck: 0.2, send: 0.4 }, bells: { db: -31, send: 0.6 }, counter: { db: -25.5, duck: 0.3, send: 0.4 } } },
  spooky: { play: spooky, room: { rt: 1.4, damp: 0.4 }, wet: 13, mix: { ticks: { db: -31, send: 0.25 }, toll: { db: -29, send: 0.6 }, comp: { db: -26, duck: 0.45, send: 0.25 }, pad: { db: -28, duck: 0.6, send: 0.2 }, lead: { db: -18, duck: 0.2, send: 0.22 } } },
  taprax: { play: taprax, room: { rt: 1.7, damp: 0.3 }, wet: 13, mix: { arp: { db: -29, duck: 0.45, send: 0.25 }, echo: { db: -29, duck: 0.2, send: 0.45 }, harm: { db: -27, duck: 0.2, send: 0.4 } } },
  railrax: { play: railrax, room: { rt: 1.1 }, wet: 15, mix: { comp: { db: -26, duck: 0.45, send: 0.2 }, harm: { db: -26, duck: 0.2, send: 0.3 } } },
  spell: { play: spell, room: { rt: 0.8 }, wet: 15, mix: { ticks: { db: -31, send: 0.2 }, comp: { db: -25, duck: 0.45, send: 0.2 }, harm: { db: -27, duck: 0.2, send: 0.3 } } },
};

const rms = (e) => +(10 * Math.log10(e / (LOOP * SR) + 1e-12)).toFixed(1);
function mixdown(B, { mix, room: walls, wet }) {
  const out = [new Float32Array(B.N), new Float32Array(B.N)], send = [new Float32Array(B.N), new Float32Array(B.N)], levels = {};
  for (const name of Object.keys(B.layers)) {
    const { db, duck = 0, send: s = 0 } = mix[name] ?? MIX[name] ?? (() => { throw new Error(`no mix level for the ${name} layer`); })();
    const was = active(B.layers[name], LOOP * SR), g = 10 ** ((db - was) / 20);
    const e = [0, 0]; // What the layer adds to each half, for the sidecar.
    for (let ch = 0; ch < 2; ch++) for (let i = 0; i < B.N; i++) {
      const v = B.layers[name][ch][i] * g * (1 - duck * (1 - B.duck[i]));
      out[ch][i] += v; send[ch][i] += v * s;
      if (i < LOOP * SR) e[i < (LOOP * SR) / 2 ? 0 : 1] += v * v;
    }
    levels[name] = { db, A: rms(e[0]), B: rms(e[1]) };
  }
  // The room comes back `wet` dB under the dry mix, whatever its size.
  const echo = room(send, walls), fade = 0.15 * SR, e = [0, 0], power = (x) => x.reduce((a, ch) => a + ch.subarray(0, LOOP * SR).reduce((b, v) => b + v * v, 0), 0);
  const g = Math.sqrt(power(out) / power(echo)) * 10 ** (-wet / 20);
  for (let ch = 0; ch < 2; ch++) for (let i = 0; i < B.N; i++) {
    const v = echo[ch][i] * g * (1 - 0.3 * (1 - B.duck[i]));
    out[ch][i] = (out[ch][i] + v) * Math.min(1, (B.N - i) / fade);
    if (i < LOOP * SR) e[i < (LOOP * SR) / 2 ? 0 : 1] += v * v;
  }
  levels.room = { A: rms(e[0]), B: rms(e[1]) };
  return { out, levels };
}

// The counter-line's first note in each bar against the bass root under
// it: first-species rules, kept to the ones that matter here.
function lint(name, S) {
  const cantus = S.bassB.map((r) => midi(r[0])), line = S.counter.map((b) => midi(b[0][0]));
  const { violations } = checkFirstSpecies([...cantus, ...cantus], line);
  for (const v of violations) if (v.rule !== "imperfect-bound") console.warn(`  ⚠️ ${name} counter-line, bar ${9 + v.index}: ${v.detail}`);
}

// Loudness of the file, and its true peak both alone and as it is played:
// with the next copy starting over its tail.
function measure(file) {
  const run = (graph) => {
    const { stderr } = spawnSync(FFMPEG, ["-hide_banner", "-nostats", "-i", file, "-filter_complex", graph, "-f", "null", "-"], { encoding: "utf8" });
    const sum = stderr.slice(stderr.lastIndexOf("Summary:"));
    return (re) => Number(sum.match(re)[1]);
  };
  const one = run("ebur128=peak=true"), two = run(`asplit[a][b];[b]adelay=${LOOP * SR}S:all=1[d];[a][d]amix=inputs=2:normalize=0,ebur128=peak=true`);
  return { lufs: one(/I:\s+(-?[\d.]+) LUFS/), lra: one(/LRA:\s+(-?[\d.]+) LU/), peak: one(/Peak:\s+(-?[\d.]+) dBFS/), loopPeak: two(/Peak:\s+(-?[\d.]+) dBFS/) };
}

// 📀 Master: the voice's pocket and a rumble filter in acdsp, then one
// static gain into the limiter, set by what the encoded MP3 measures.
function master(name, mix) {
  const pre = `${OUT}/${name}-mix.wav`, eqd = `${OUT}/${name}-eq.wav`, wav = `${OUT}/${name}.wav`, mp3 = `${LIB}/tune-${name}.mp3`;
  writeWav(pre, mix);
  const r = processWav(pre, eqd, chain(eq({ type: "hp", f: 28 }), eq({ type: "peak", f: 3200, q: 1.3, g: -3 })), { float: true, quiet: true });
  if (!r.ok) throw new Error(`acdsp: ${r.stderr}`);
  const src = readWav(eqd);
  let gain = 10 ** ((LUFS - measure(eqd).lufs) / 20), ceil = 10 ** ((PEAK - 1) / 20), m, cut;
  for (let pass = 0; pass < 6; pass++) {
    const y = src.map((ch) => ch.map((v) => v * gain));
    cut = limit(y, ceil, LOOP * SR);
    writeWav(wav, y);
    const e = spawnSync(FFMPEG, ["-hide_banner", "-loglevel", "error", "-y", "-i", wav, "-map_metadata", "-1",
      "-c:a", "libmp3lame", "-b:a", "128k", "-ar", String(SR), "-ac", "2", mp3], { encoding: "utf8" });
    if (e.status !== 0) throw new Error(`ffmpeg: ${e.stderr}`);
    m = measure(mp3);
    if (Math.abs(m.lufs - LUFS) <= 0.1 && m.loopPeak <= PEAK) break;
    gain *= 10 ** ((LUFS - m.lufs) / 20);
    if (m.loopPeak > PEAK - 0.1) ceil *= 10 ** ((PEAK - 0.2 - m.loopPeak) / 20);
  }
  return { ...m, gainDb: 20 * Math.log10(gain), limiterDb: cut, ceilDb: 20 * Math.log10(ceil), mp3 };
}

const want = process.argv[2];
if (want && !SETS[want]) throw new Error(`no set called ${want}: ${Object.keys(SETS).join(", ")}`);
mkdirSync(OUT, { recursive: true });
mkdirSync(LIB, { recursive: true });
for (const name of want ? [want] : Object.keys(SETS)) {
  const t0 = Date.now(), set = SETS[name], B = band({ len: LEN, loop: LOOP, seed: [...name].reduce((h, ch) => h * 31 + ch.charCodeAt(0), 7), bellDir: `${OUT}/bells` });
  lint(name, SCORE[name]);
  set.play(B, SCORE[name]);
  const { out, levels } = mixdown(B, set), stats = master(name, out);
  writeFileSync(`${OUT}/${name}.json`, JSON.stringify({ name, ...stats, levels }, null, 2));
  console.log(`🎶 ${name}: ${stats.lufs} LUFS, ${stats.peak} dBTP (${stats.loopPeak} looped), LRA ${stats.lra}, gain ${stats.gainDb.toFixed(1)} dB, limiter ${stats.limiterDb.toFixed(1)} dB, ${((Date.now() - t0) / 1000).toFixed(0)} s → ${stats.mp3}`);
}
