#!/usr/bin/env node
// moonbattle.mjs — battle themes that turn with the moon, for Artur's island-crisis.
//
// Five themes, each with its own tune, key, metre, lead and drums, so no two fights sound alike. Four
// belong to a phase of the moon and the fifth, the eclipse, to the rare fight.
//   · new      E Phrygian, 100, 4/4: bronze handbells a long way apart over a slow wobble bass, toms
//   · waxing   A Dorian, 150, 4/4: a rock riff on a buzzing plucked string, rave stabs off the beat
//   · full     F Aeolian, 138 in half time: a slow wide saw lead with glass over it, long bass notes
//   · waning   C Dorian, 126, 5/4: glass bells falling over a pumping bass
//   · eclipse  D double harmonic, 168, 7/8: a saw subject, a church bell tolling the tonic
// Under each is its air: surf and a breathing drone on the tonic, and a long hall.
// Every theme is 32 bars (A A B A) and loops without a seam: whatever rings past the last bar is folded
// back onto the first, and the master is a fixed gain and a soft clip, which have no memory.
//
//   node pop/moonbattle/bin/moonbattle.mjs            → out/moonbattle-<theme>.{wav,mp3,ogg}, out/moonbattle.json
//   node pop/moonbattle/bin/moonbattle.mjs full       one theme

import { writeFileSync, mkdirSync, existsSync } from "node:fs";
import { resolve, dirname } from "node:path";
import { fileURLToPath } from "node:url";
import { spawnSync, execFileSync } from "node:child_process";
import { bjorklund } from "../../lib/necklace.mjs";
import { generateFirstSpecies } from "../../lib/counterpoint.mjs";
import { bellSampleBank } from "../../lib/bell.mjs";
import { readWavMono } from "../../lib/wav.mjs";
import { mixEventSupersaw } from "../../dance/synths/supersaw.mjs";
import { mixEventSinePower } from "../../dance/synths/sinepower.mjs";
import { mixEventWobble } from "../../dance/synths/wobble.mjs";
import { mixEventZitar } from "../../hippyhayzard/synths/zitar.mjs";
import { mixEventHoover } from "../../hippyhayzard/synths/hoover.mjs";
import { makeBufferSynth } from "../../dance/synths/bus.mjs";

const OUT = resolve(dirname(fileURLToPath(import.meta.url)), "../out");
const SR = 48_000, BARS = 32, TAIL = 8;
const LUFS = -15;                                          // under a single's level, so the game's sounds sit on top
const mod = (a, n) => ((a % n) + n) % n;
const hz = (m) => 440 * 2 ** ((m - 69) / 12);
const rng = (seed) => () => ((seed = (seed * 1664525 + 1013904223) >>> 0) / 2 ** 32);
const onsets = (k, n, rot = 0) => new Set(bjorklund(k, n, rot).onsets);

// ── the themes ────────────────────────────────────────────────────────
// A phrase is two bars of [degree, steps]; degree 0 is the tonic, 7 the octave. A step is a sixteenth, or
// in the full moon's 12/8 an eighth. Every theme has its own tune, key, metre, lead and drums: the first
// batch played one tune four ways and three of them were heard as one track at three speeds.
// moon: where in the cycle a theme belongs, 0 new → .5 full → 1 new again.
// bass: [step, steps, 0 root | 1 octave | 2 fifth, gain].
const R = 0, O = 1, F = 2;
const THEMES = {
  // a slow stalk: bells a long way apart over a bass that opens and shuts
  new: {
    moon: 0, tonic: 64, key: "E", scale: [0, 1, 3, 5, 7, 8, 10], mode: "Phrygian", bpm: 100, bar: 16, meter: "4/4",
    a: [[[0, 6], [1, 2], [0, 4], [-3, 4], [4, 6], [3, 2], [1, 8]], [[0, 6], [1, 2], [0, 4], [-3, 4], [2, 4], [1, 4], [0, 8]]],
    b: [[[4, 8], [5, 4], [4, 4], [7, 8], [5, 8]], [[4, 8], [5, 4], [7, 4], [8, 6], [7, 2], [4, 8]]],
    chordsA: [0, 0, 1, 0, 0, 0, 6, 0], chordsB: [5, 5, 3, 3, 5, 5, 1, 1],
    lead: "bronze", wobble: "woe", wobbleGain: .3, bass: [[0, 16, R, 1]], bassCut: 700, arp: "bells", pad: 1, echo: 3,
    drums: { kick: [0, 6, 11], rim: [8], hat: [...onsets(7, 16)], toms: [...onsets(5, 16, 3)] },
    air: { wash: .55, drone: .6, rt60: 3.2, wet: 1.5, open: true },
  },
  // a rock riff: a buzzing plucked string, rave stabs off the beat, a kick that pushes
  waxing: {
    moon: .25, tonic: 57, key: "A", scale: [0, 2, 3, 5, 7, 9, 10], mode: "Dorian", bpm: 150, bar: 16, meter: "4/4",
    a: [[[0, 2], [0, 1], [2, 1], [0, 2], [3, 2], [2, 2], [0, 2], [-1, 2], [0, 2], [0, 2], [0, 1], [2, 1], [0, 2], [3, 2], [4, 2], [6, 2], [4, 4]],
        [[0, 2], [0, 1], [2, 1], [0, 2], [3, 2], [2, 2], [0, 2], [-1, 2], [0, 2], [7, 2], [6, 1], [4, 1], [3, 2], [2, 2], [0, 2], [-1, 2], [0, 4]]],
    b: [[[4, 4], [4, 2], [6, 2], [7, 4], [6, 2], [4, 2], [3, 4], [3, 2], [4, 2], [2, 8]], [[4, 4], [4, 2], [6, 2], [7, 4], [9, 4], [8, 2], [7, 2], [6, 2], [4, 2], [7, 8]]],
    chordsA: [0, 0, 6, 3, 0, 0, 6, 4], chordsB: [3, 3, 0, 0, 3, 3, 4, 4],
    lead: "zitar", leadOct: 12, stabs: [6, 14], bass: [[0, 2, R, 1], [2, 1, R, .7], [3, 1, R, .7], [4, 2, O, .8], [7, 1, R, .8], [8, 2, R, 1], [10, 2, R, .8], [12, 2, O, .8], [14, 2, F, .8]], bassCut: 1100, pad: .4, echo: 3,
    drums: { kick: [0, 7, 8, 10], snare: [4, 12], hat: [0, 2, 4, 6, 8, 10, 12], open: [14] },
    air: { wash: .22, drone: .3, rt60: 2.2, wet: 1.2 },
  },
  // wide and bright, in half time: a slow saw lead with glass over it, long bass notes, one snare a bar.
  // (It was a gallop in 12/8 in harmonic minor with a triplet arpeggio, and Artur heard a circus.)
  full: {
    moon: .5, tonic: 65, key: "F", scale: [0, 2, 3, 5, 7, 8, 10], mode: "Aeolian", bpm: 138, bar: 16, meter: "4/4",
    a: [[[0, 6], [4, 6], [7, 4], [6, 6], [4, 2], [2, 8]], [[0, 6], [4, 6], [7, 4], [8, 6], [7, 2], [4, 8]]],
    b: [[[9, 8], [7, 4], [6, 4], [5, 8], [4, 8]], [[9, 8], [7, 4], [11, 4], [10, 6], [9, 2], [7, 8]]],
    chordsA: [0, 5, 3, 6, 0, 5, 2, 6], chordsB: [5, 6, 0, 0, 5, 6, 3, 4],
    lead: "saw", saw: { cut: 3200, octave: .3, attack: .06, decay: .35 }, shimmer: .22, arp: "bells", bass: [[0, 8, R, 1], [8, 6, R, .8], [14, 2, O, .6]], bassCut: 600, pad: 1.2, echo: 3,
    drums: { kick: [0, 10], snare: [8], hat: [0, 4, 8, 12], toms: [14, 15] },
    air: { wash: .5, drone: .5, rt60: 3.4, wet: 1.6, open: true },
  },
  // five in a bar: glass bells falling over a bass that pumps, a falling arpeggio
  waning: {
    moon: .75, tonic: 60, key: "C", scale: [0, 2, 3, 5, 7, 9, 10], mode: "Dorian", bpm: 126, bar: 20, meter: "5/4",
    a: [[[4, 4], [2, 2], [1, 2], [0, 4], [1, 2], [2, 6], [4, 4], [2, 2], [1, 2], [0, 4], [-1, 2], [-3, 6]], [[4, 4], [2, 2], [1, 2], [0, 4], [1, 2], [2, 6], [3, 4], [2, 2], [1, 2], [2, 4], [1, 2], [0, 6]]],
    b: [[[7, 6], [6, 4], [4, 6], [5, 4], [6, 6], [4, 4], [2, 10]], [[7, 6], [6, 4], [4, 6], [5, 4], [4, 4], [2, 4], [1, 4], [0, 8]]],
    chordsA: [0, 0, 3, 3, 0, 0, 6, 6], chordsB: [5, 5, 2, 2, 5, 5, 6, 4],
    lead: "glass", leadOct: 12, wobble: "bomp", wobbleGain: .5, arp: [3, 2, 1, 0, 2], bass: [[0, 6, R, 1], [6, 2, F, .8], [8, 4, R, .9], [12, 4, O, .8], [16, 4, F, .8]], bassCut: 1000, pad: .9, echo: 3,
    drums: { kick: [0, 10, 12], snare: [8, 16], hat: [0, 2, 4, 6, 8, 10, 12, 14, 16, 18], toms: [18, 19] },
    air: { wash: .45, drone: .45, rt60: 3, wet: 1.5, open: true },
  },
  // the rare fight, 2+2+3: its own subject, a church bell tolling the tonic
  eclipse: {
    moon: null, tonic: 62, key: "D", scale: [0, 1, 4, 5, 7, 8, 11], mode: "double harmonic", bpm: 168, bar: 14, meter: "7/8",
    a: [[[0, 3], [1, 1], [0, 2], [4, 2], [3, 2], [1, 2], [0, 2], [6, 3], [5, 1], [4, 2], [3, 2], [4, 2], [1, 4]], [[0, 3], [1, 1], [0, 2], [4, 2], [3, 2], [1, 2], [0, 2], [7, 4], [6, 2], [4, 2], [1, 2], [0, 4]]],
    b: [[[7, 8], [6, 6], [5, 8], [4, 6]], [[8, 8], [7, 6], [6, 4], [4, 4], [1, 6]]],
    chordsA: [0, 0, 1, 0, 0, 0, 5, 4], chordsB: [5, 5, 3, 3, 5, 5, 1, 4],
    lead: "saw", saw: { cut: 5200, octave: .3, detune: 30 }, toll: true, arp: [0, 1, 2, 3], bass: [[0, 2, R, 1], [2, 2, R, .75], [4, 2, R, 1], [6, 2, R, .75], [8, 2, R, 1], [10, 1, O, .75], [11, 1, R, .75], [12, 1, R, .75], [13, 1, O, .75]], bassCut: 900, pad: .6, echo: 3,
    drums: { kick: [0, 8, 11], snare: [4, 12], hat: [...Array(14).keys()] },
    air: { wash: .28, drone: .5, rt60: 2.4, wet: 1.25 },
  },
};

// ── bells ─────────────────────────────────────────────────────────────
// The bell engine solves a shell for every strike (14 s each), so each kind is struck once at A4 and
// played at other pitches by speed, like a sampler.
const BELLS = { bronze: ["bronze", "handbell", 3], glass: ["glass", "glass", 3], church: ["bronze", "church", 6] };
const bellCache = {};
function bell(kind) {
  if (bellCache[kind]) return bellCache[kind];
  const [material, geometry, dur] = BELLS[kind], dir = resolve(OUT, "bells");
  mkdirSync(dir, { recursive: true });
  const file = resolve(dir, `bell-${geometry}-${material}-A4.wav`);
  if (!existsSync(file)) bellSampleBank({ notes: ["A4"], material, geometry, dur, dir });
  return (bellCache[kind] = readWavMono(file).samples);
}
function strike(out, kind, t, midi, gain) {
  const y = bell(kind), rate = hz(midi) / 440, i0 = Math.floor(t * SR), n = Math.floor((y.length - 1) / rate);
  for (let i = 0; i < n && i0 + i < out.length; i++) {
    const p = i * rate, k = Math.floor(p), f = p - k;
    out[i0 + i] += (y[k] * (1 - f) + y[k + 1] * f) * gain;
  }
}

// ── drums ─────────────────────────────────────────────────────────────
function drum(out, kind, t, vel, noise, tone = 110) {
  const i0 = Math.floor(t * SR);
  const [len, f0, f1, sweep, body, hiss, hissDecay] = {
    kick:  [.32, 165, 46, .035, 1, .12, .006],
    snare: [.22, 230, 185, .02, .45, .9, .055],
    rim:   [.07, 820, 780, .01, .5, .5, .008],
    hat:   [.05, 0, 0, 1, 0, .55, .012],
    open:  [.22, 0, 0, 1, 0, .5, .07],
    crash: [1.6, 0, 0, 1, 0, .6, .45],
    tom:   [.34, tone * 1.5, tone, .05, .9, .1, .01],
  }[kind];
  let ph = 0, lp = 0;
  for (let i = 0, n = Math.floor(len * SR); i < n && i0 + i < out.length; i++) {
    const s = i / SR, f = f1 + (f0 - f1) * Math.exp(-s / sweep);
    ph += f / SR;
    const w = noise() * 2 - 1;
    lp += (w - lp) * (kind === "snare" || kind === "kick" ? .5 : .12);
    const air = kind === "snare" || kind === "kick" ? lp : w - lp;       // hats and crashes keep only the top
    out[i0 + i] += vel * (body * Math.sin(2 * Math.PI * ph) * Math.exp(-s / (len / 4)) + hiss * air * Math.exp(-s / hissDecay)) * Math.min(1, i / 48);
  }
}

// ── effects ───────────────────────────────────────────────────────────
function lowpass(x, cut, q = .8) {
  const w = 2 * Math.PI * cut / SR, al = Math.sin(w) / (2 * q), c = Math.cos(w), a0 = 1 + al;
  const b0 = (1 - c) / 2 / a0, b1 = (1 - c) / a0, a1 = -2 * c / a0, a2 = (1 - al) / a0;
  let x1 = 0, x2 = 0, y1 = 0, y2 = 0;
  for (let i = 0; i < x.length; i++) {
    const y = b0 * x[i] + b1 * x1 + b0 * x2 - a1 * y1 - a2 * y2;
    x2 = x1; x1 = x[i]; y2 = y1; y1 = y; x[i] = y;
  }
  return x;
}
function echo(x, sec, feedback, mix) {
  const d = Math.round(sec * SR), y = new Float32Array(x.length);
  for (let i = 0; i < x.length; i++) y[i] = x[i] + (i >= d ? y[i - d] * feedback : 0);
  for (let i = 0; i < x.length; i++) y[i] = (y[i] - x[i]) * mix;
  return y;                                                             // the repeats only
}
function hall(x, seed, rt60 = 1.7) {
  const y = new Float32Array(x.length);
  for (const ms of [29.7, 37.1, 41.1, 43.7].map((v) => v + seed)) {
    const d = Math.round(ms / 1000 * SR), g = 10 ** (-3 * (ms / 1000) / rt60), buf = new Float32Array(d);
    let lp = 0;
    for (let i = 0, p = 0; i < x.length; i++, p = (p + 1) % d) {
      const o = buf[p];
      lp += (o - lp) * .45;
      buf[p] = x[i] + lp * g;
      y[i] += o * .25;
    }
  }
  for (const ms of [5, 1.7].map((v) => v + seed / 7)) {
    const d = Math.round(ms / 1000 * SR), buf = new Float32Array(d);
    for (let i = 0, p = 0; i < y.length; i++, p = (p + 1) % d) {
      const o = buf[p], v = y[i] + o * .5;
      buf[p] = v; y[i] = o - v * .5;
    }
  }
  return y;
}

// ── air ───────────────────────────────────────────────────────────────
// The place the fight is in: surf (noise through a lowpass that opens and shuts, four waves to the loop
// on one side and five on the other) and a drone on the tonic and its fifth that breathes. Both are made
// the length of the loop, a whole number of cycles of everything, so they have no seam either.
function air(l, r, th) {
  const N = l.length, T = N / SR, whole = (f) => Math.round(f * T) / T, base = th.tonic - 24 < 31 ? th.tonic - 12 : th.tonic - 24;
  [l, r].forEach((out, ch) => {
    const waves = 4 + ch;
    let lp = 0, lp2 = 0;
    for (let pass = 0; pass < 2; pass++) {                              // once round to settle the filter, once to keep
      const again = rng(91 + ch * 17 + th.bpm);
      for (let i = 0; i < N; i++) {
        const swell = .5 - .5 * Math.cos(2 * Math.PI * waves * i / N), k = .004 + .05 * swell * swell;
        lp += (again() * 2 - 1 - lp) * k; lp2 += (lp - lp2) * k;
        if (pass) out[i] += lp2 * th.air.wash * (.5 + swell) * 3.2;
      }
    }
    [[0, 1, 2], [7, .5, 3], [12, .35, 5], [19, .16, 7]].forEach(([semis, amp, breaths], v) => {
      const f = whole(hz(base + semis) * (1 + (ch ? .0015 : -.0015) * v)), ph = v * 1.3 + ch;
      for (let i = 0; i < N; i++) out[i] += Math.sin(2 * Math.PI * f * i / SR + ph) * amp * th.air.drone * .18 * (.65 + .35 * Math.sin(2 * Math.PI * breaths * i / N + ph));
    });
  });
}

// ── a theme ───────────────────────────────────────────────────────────
function render(id) {
  const th = THEMES[id], { scale, tonic } = th, BAR = th.bar, step = 60 / th.bpm / (th.div ?? 4);
  const N = Math.round(BARS * BAR * step * SR), LEN = N + TAIL * SR;
  const bus = Object.fromEntries(["lead", "second", "bells", "stabs", "arp", "pad", "bass", "drums", "kick"].map((k) => [k, new Float32Array(LEN)]));
  const at = (bar, s = 0) => (bar * BAR + s) * step;
  const pitch = (deg, base = tonic) => base + 12 * Math.floor(deg / 7) + scale[mod(deg, 7)];
  const noise = rng(7 + th.bpm), kicks = [], notes = [];

  // Form: A (the tune alone), A (with the arpeggio or stabs), B (the lift), A (everything).
  const form = [...Array(BARS / 2)].map((_, i) => {
    const sec = Math.floor(i / 4), inB = sec === 2;
    return { bar: i * 2, sec, phrase: (inB ? th.b : th.a)[i % 2], chords: inB ? th.chordsB : th.chordsA };
  });
  const chordAt = (bar) => form[Math.floor(bar / 2)].chords[bar % 8];

  // the tune, and from B on (where a theme asks for one) a second voice found above it
  for (const { bar, sec, phrase } of form) {
    let s = 0;
    const line = phrase.map(([deg, len]) => { const n = { s, len, midi: pitch(deg) + (th.leadOct ?? 0) }; s += len; return n; });
    if (s !== 2 * BAR) throw new Error(`${id}: a phrase is ${s} steps, not ${2 * BAR}`);
    const above = th.second && sec >= 2 ? generateFirstSpecies(line.map((n) => n.midi), { tonic: tonic % 12, scale, minAbove: 3, maxAbove: 12 }) : null;
    line.forEach((n, k) => {
      const t = at(bar, n.s), durSec = n.len * step * .92, soft = sec === 0 ? .85 : 1;
      notes.push({ bar: bar + 1 + Math.floor(n.s / BAR), step: n.s % BAR, len: n.len, midi: n.midi });
      if (th.lead === "saw") {
        const saw = { preset: "lead", decay: th.saw.decay ?? .09, attack: th.saw.attack ?? .008, detuneCents: th.saw.detune ?? 18 };
        mixEventSupersaw({ midi: n.midi, startSec: t, durSec, gain: soft }, bus.lead, saw);
        if (th.saw.octave && sec >= 1) mixEventSupersaw({ midi: n.midi + 12, startSec: t, durSec, gain: th.saw.octave }, bus.lead, saw);
        if (th.shimmer && sec >= 1) strike(bus.bells, "glass", t, n.midi + 12, th.shimmer);
      } else if (th.lead === "zitar") {
        mixEventZitar({ midi: n.midi, startSec: t, durSec: Math.max(durSec, .25), gain: .9 * soft }, bus.lead, { preset: "lead" });
        if (sec >= 1) mixEventZitar({ midi: n.midi - 12, startSec: t, durSec: Math.max(durSec, .25), gain: .5 }, bus.lead, { preset: "lead" });
      } else strike(bus.bells, th.lead, t, n.midi, .65 * soft);
      if (above) mixEventSupersaw({ midi: above[k], startSec: t, durSec, gain: .5 }, bus.second, { preset: "stab", decay: .12 });
    });
  }

  for (let bar = 0; bar < BARS; bar++) {
    const sec = Math.floor(bar / 8), root = chordAt(bar), last = bar % 8 === 7, triad = [root, root + 2, root + 4];
    const lows = [pitch(root, tonic - 24), pitch(root, tonic - 24) + 12, pitch(root + 4, tonic - 24)];
    const low = lows[0] < 31 ? 12 : 0;                                  // keep the bass above the bottom of a small speaker

    // pad: the chord, held for the bar
    for (const deg of triad) mixEventSinePower({ midi: pitch(deg, tonic - 12), startSec: at(bar), durSec: BAR * step, gain: .3 * th.pad }, bus.pad, { preset: "pad", attack: .12, decay: .5 });

    // bass: a saw over a sine, or a wobble where the theme has one
    for (const [s, len, which, gain] of th.bass) {
      const midi = lows[which] + low, t = at(bar, s), durSec = len * step * .9;
      if (th.wobble) mixEventWobble({ midi, startSec: t, durSec, gain: th.wobbleGain * gain, preset: th.wobble }, bus.bass, { bpm: th.bpm });
      else {
        const sound = makeBufferSynth(bus.bass, t, SR);
        sound.synth({ type: "sawtooth", tone: hz(midi), duration: durSec, volume: .5 * gain, attack: .004, decay: .05 });
        sound.synth({ type: "sine", tone: hz(midi), duration: durSec, volume: .55 * gain, attack: .004, decay: .05 });
      }
    }

    // from the second A on: an arpeggio, bells on a Euclidean five, or stabs off the beat
    if (sec >= 1 && Array.isArray(th.arp)) {
      const tones = [root, root + 2, root + 4, root + 7, root + 9];
      for (let s = 0; s < BAR; s++) {
        const sound = makeBufferSynth(bus.arp, at(bar, s), SR);
        sound.synth({ type: "triangle", tone: hz(pitch(tones[th.arp[s % th.arp.length]], tonic + (tonic < 60 ? 12 : 0))), duration: step * .8, volume: s % (th.div ?? 4) ? .32 : .45, attack: .003, decay: .05 });
      }
    }
    if (th.arp === "bells" && sec >= 1) for (const s of onsets(5, BAR, bar % 2 ? 2 : 0)) strike(bus.bells, "bronze", at(bar, s), pitch(triad[s % 3] + 7), .16);
    if (th.stabs && sec >= 1) for (const s of th.stabs) for (const deg of [root, root + 4]) mixEventHoover({ midi: pitch(deg, tonic + 12), startSec: at(bar, s), durSec: step * 1.6, gain: .45 }, bus.stabs, { preset: "stab" });
    if (th.toll && bar % 4 === 0) strike(bus.bells, "church", at(bar), tonic - 12, .6);

    // drums
    const hit = (kind, s, vel, tone) => { drum(kind === "kick" ? bus.kick : bus.drums, kind, at(bar, s), vel, noise, tone); if (kind === "kick") kicks.push(at(bar, s)); };
    const fillFrom = last ? Math.floor(BAR / 2) : BAR;                  // the last bar of a section gives its second half to a fill
    const pat = th.drums, beat = th.div ?? 4;
    if (bar % 8 === 0 && bar) hit("crash", 0, .5);
    const open = th.air.open && sec === 0 && !last;                     // the first A is left to the air: no kick, no snare
    for (const s of pat.kick) if (s < fillFrom && !open) hit("kick", s, 1);
    for (const s of pat.snare ?? []) if (s < fillFrom && !open) hit("snare", s, .9);
    for (const s of pat.rim ?? []) if (s < fillFrom) hit("rim", s, .8);
    for (const s of pat.hat) if (s < fillFrom && !(sec === 0 && s % 2)) hit("hat", s, s % beat === 0 ? .55 : s % 2 ? .3 : .42);
    for (const s of pat.open ?? []) if (s < fillFrom) hit("open", s, .32);
    for (const s of pat.toms ?? []) if (s < fillFrom && (pat.rim || bar % 2)) hit("tom", s, .5, hz(lows[0] + 24 + (s % 3) * 5));
    if (last) for (let s = fillFrom, k = 0; s < BAR; s++, k++) {        // a roll that climbs, toms falling under it
      hit("snare", s, .35 + .6 * k / (BAR - fillFrom));
      if (k % 2 === 0) hit("tom", s, .6, hz(lows[0] + 36 - k));
      if (sec >= 2 && k % 2 === 0) hit("kick", s, .8);
    }
  }

  // ── mix ───────────────────────────────────────────────────────────
  lowpass(bus.lead, th.saw?.cut ?? 6000); lowpass(bus.second, 4200); lowpass(bus.stabs, 5000); lowpass(bus.bass, th.bassCut); lowpass(bus.arp, 5200); lowpass(bus.pad, 2600);
  // the kick pushes the bass, pad and arpeggio down for a moment
  const duck = new Float32Array(LEN).fill(1);
  for (const t of kicks) for (let i = Math.floor(t * SR), k = 0; k < .22 * SR && i < LEN; i++, k++) duck[i] = Math.min(duck[i], 1 - .55 * Math.exp(-k / (.07 * SR)));
  for (const k of ["bass", "pad", "arp"]) for (let i = 0; i < LEN; i++) bus[k][i] *= duck[i];

  const mix = { lead: [1.05, -.08, .22], second: [.5, .3, .25], stabs: [.5, .3, .2], bells: [.75, .1, .35], arp: [.42, -.35, .2], pad: [.55, 0, .3], bass: [.7, 0, 0], drums: [.95, .05, .12], kick: [.8, 0, 0] };
  const L = new Float32Array(LEN), R = new Float32Array(LEN), send = new Float32Array(LEN);
  const repeats = { lead: echo(bus.lead, th.echo * step, .34, .26), bells: echo(bus.bells, th.echo * step, .4, .3) };
  for (const [k, [gain, pan, wet]] of Object.entries(mix)) {
    const l = gain * Math.cos((pan + 1) * Math.PI / 4), r = gain * Math.sin((pan + 1) * Math.PI / 4), e = repeats[k];
    for (let i = 0; i < LEN; i++) {
      L[i] += bus[k][i] * l; R[i] += bus[k][i] * r; send[i] += bus[k][i] * gain * wet * th.air.wet;
      if (e) { L[i] += e[i] * gain * .5; R[i] += e[i] * gain * .9; send[i] += e[i] * gain * wet; }      // the repeats sit to the right
    }
  }
  const wetL = hall(send, 0, th.air.rt60), wetR = hall(send, 2.3, th.air.rt60);
  // fold what rings past the last bar back onto the first, so the loop has no seam
  const l = new Float32Array(N), r = new Float32Array(N);
  for (let i = 0; i < LEN; i++) { l[i % N] += L[i] + wetL[i]; r[i % N] += R[i] + wetR[i]; }
  const rms = (y) => 20 * Math.log10(Math.sqrt(y.reduce((a, v) => a + v * v, 0) / N) + 1e-9), dry = rms(l), only = new Float32Array(N);
  air(only, new Float32Array(N), th); air(l, r, th);
  if (process.env.MOONBATTLE_BUSES) console.log("air    ", rms(only).toFixed(1), "under a mix at", dry.toFixed(1));
  if (process.env.MOONBATTLE_BUSES) for (const [k, b] of Object.entries(bus)) console.log(k.padEnd(7), b.some(Number.isNaN) ? "NaN" : (20 * Math.log10(Math.sqrt(b.reduce((a, v) => a + v * v, 0) / N) + 1e-9)).toFixed(1));
  return { id, th, N, l, r, notes, BAR };
}

// ── master: a fixed gain into a soft clip, set by measuring ────────────
function write(file, l, r, gain) {
  const n = l.length, buf = Buffer.alloc(44 + n * 4), clip = (v) => Math.tanh(v * gain * 1.1) / 1.1 * .97;
  buf.write("RIFF", 0); buf.writeUInt32LE(36 + n * 4, 4); buf.write("WAVEfmt ", 8); buf.writeUInt32LE(16, 16); buf.writeUInt16LE(1, 20);
  buf.writeUInt16LE(2, 22); buf.writeUInt32LE(SR, 24); buf.writeUInt32LE(SR * 4, 28); buf.writeUInt16LE(4, 32); buf.writeUInt16LE(16, 34);
  buf.write("data", 36); buf.writeUInt32LE(n * 4, 40);
  for (let i = 0; i < n; i++) { buf.writeInt16LE(Math.round(clip(l[i]) * 32767), 44 + i * 4); buf.writeInt16LE(Math.round(clip(r[i]) * 32767), 46 + i * 4); }
  writeFileSync(file, buf);
}
function loudness(file) {
  // measured over two turns of the loop, as it will be heard
  const log = spawnSync("ffmpeg", ["-nostats", "-stream_loop", "1", "-i", file, "-af", "ebur128=peak=true", "-f", "null", "-"]).stderr.toString();
  const tail = log.slice(log.lastIndexOf("Summary:"));
  return { lufs: +tail.match(/I:\s+(-?[\d.]+) LUFS/)[1], peak: +tail.match(/Peak:\s+(-?[\d.]+) dBFS/)[1], lra: +tail.match(/LRA:\s+(-?[\d.]+) LU/)[1] };
}

mkdirSync(OUT, { recursive: true });
const want = process.argv.slice(2).filter((a) => THEMES[a]), ids = want.length ? want : Object.keys(THEMES), manifest = [];
for (const id of ids) {
  const t0 = Date.now(), { th, N, l, r, notes, BAR } = render(id), wav = resolve(OUT, `moonbattle-${id}.wav`);
  let peak = 0;
  for (let i = 0; i < N; i++) peak = Math.max(peak, Math.abs(l[i]), Math.abs(r[i]));
  let gain = .5 / peak, m;
  for (let pass = 0; pass < 4; pass++) { write(wav, l, r, gain); m = loudness(wav); if (Math.abs(m.lufs - LUFS) < .15) break; gain *= 10 ** ((LUFS - m.lufs) / 20); }
  // the edges of the loop meet: the jump from the last sample to the first is no bigger than any other step
  let seam = Math.abs(l[0] - l[N - 1]), stepMax = 0;
  for (let i = 1; i < N; i++) stepMax = Math.max(stepMax, Math.abs(l[i] - l[i - 1]));
  execFileSync("ffmpeg", ["-v", "error", "-y", "-i", wav, "-c:a", "libmp3lame", "-b:a", "256k", wav.replace(".wav", ".mp3")]);
  execFileSync("ffmpeg", ["-v", "error", "-y", "-i", wav, "-c:a", "libopus", "-b:a", "128k", wav.replace(".wav", ".ogg")]);
  manifest.push({ id, file: `moonbattle-${id}`, moon: th.moon, bpm: th.bpm, meter: th.meter, stepsPerBar: BAR, bars: BARS, key: th.key, mode: th.mode, scale: th.scale,
    loopSamples: N, loopSeconds: +(N / SR).toFixed(4), sampleRate: SR, ...m, seam: +(seam / stepMax).toFixed(3), notes });
  console.log(`${id.padEnd(8)} ${th.bpm} bpm  ${(N / SR).toFixed(2)} s  ${m.lufs} LUFS  peak ${m.peak} dBFS  LRA ${m.lra}  seam ${(seam / stepMax).toFixed(2)}  (${((Date.now() - t0) / 1000).toFixed(0)} s)`);
}
if (!want.length) writeFileSync(resolve(OUT, "moonbattle.json"), JSON.stringify({ themes: manifest }, null, 1));
