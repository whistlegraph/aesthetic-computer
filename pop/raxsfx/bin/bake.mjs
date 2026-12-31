#!/usr/bin/env node
// raxsfx: Rax's sounds, baked to WAV for pop tracks (2026-12-15, @jeffrey, on gunrunmicro: "i wonder if some
// sounds could be replaced with 'rax' sounds", "like our arepggiated smg", "the rail gun too", "and shotgun",
// "and what about jump", "and slide sounds", "the sounds from opening and closing the wrist watch the
// helllloooo", "type adlibs we coul duse!", "we can store this linkage in a 'raxsfx' dir in /pop").
//
//   node pop/raxsfx/bin/bake.mjs                 → pop/raxsfx/out/<name>.wav (48 kHz mono, peak −1 dBFS)
//   node pop/raxsfx/bin/bake.mjs --say "gun run=g ah n | r ah n" [--say …]   also bake ad-libs of your own
//
// Every sound is the one rax plays, rendered offline from rax's own code, so a change in rax is a re-bake away:
//   guns    rax/smash-sfx.mjs `report` and `pulse` (pure) under sfx.mjs's chip voices and noise, re-drawn here
//           as sfx.mjs `voice` (oscillator, exponential slide and envelope) and `noise` (white noise, lowpass
//           swept from → to)
//   arp     sfx.mjs `rackShot`: pipes.mp3 / grate.mp3 at 1.4×, 0.28 s, held to 48% then let down
//   moves   sfx.mjs `jump`, `crouch`, the slide's scuff (`motion`, gait slide), `land`, `flap`
//   wrist   sfx.mjs `sleeve` (the watch raised / lowered) and `device` cues (dock, spin, vent, brake)
//   voice   rax/drone-sfx.mjs `LINES`: the wrist drone's formant voice (`renderPhones`), each line spoken
//           (voice-<line>), and sung by AesthetiVox (the WORLD singer, system/…/lib/aesthetivox.wasm, run
//           here under node): the four wrist songs on their own notes (SONGS), every other line a word a note,
//           C5 then E5 (sung-<line>)
// The names, and what each is, are in pop/raxsfx/index.mjs; a track asks for them through it.
import { writeFileSync, mkdirSync, existsSync, renameSync, rmSync } from "node:fs";
import { execFileSync } from "node:child_process";
import { resolve, dirname } from "node:path";
import { fileURLToPath } from "node:url";
import { sing, SPOKEN } from "../sing.mjs";
import { report, pulse } from "../../../rax/smash-sfx.mjs";
import { LINES, SONGS, renderPhones, joinSung } from "../../../rax/drone-sfx.mjs";

const HERE = dirname(fileURLToPath(import.meta.url));
const ROOT = resolve(HERE, "../../..");
const OUT = resolve(HERE, "../out");
const RAX = resolve(ROOT, "rax");
const SR = 48000, MASTER = 1.8, SMASH = 0.1 * MASTER;

const buf = (seconds) => new Float32Array(Math.ceil(seconds * SR));
const add = (d, s, at = 0, gain = 1) => { const o = Math.round(at * SR); for (let i = 0; i < s.length && o + i < d.length; i++) d[o + i] += s[i] * gain; };
const resample = (x, from, rate = 1) => { const step = rate * from / SR, n = Math.floor((x.length - 1) / step), y = new Float32Array(n); for (let i = 0; i < n; i++) { const p = i * step, j = p | 0, f = p - j; y[i] = x[j] * (1 - f) + x[j + 1] * f; } return y; };

// sfx.mjs voice
function voice(d, f, duration, { volume = .04, type = "triangle", at = 0, slide = 0, sweep = duration, attack = .008, hold = 0 } = {}) {
  const n = Math.ceil(duration * SR), o = Math.round(at * SR), v = volume * MASTER;
  let phase = 0;
  for (let i = 0; i < n && o + i < d.length; i++) {
    const t = i / SR, hz = slide ? f * slide ** Math.min(1, t / sweep) : f;
    phase += hz / SR; const p = phase % 1;
    const w = type === "sine" ? Math.sin(2 * Math.PI * p) : type === "square" ? (p < .5 ? 1 : -1) : type === "sawtooth" ? 2 * p - 1 : 1 - 4 * Math.abs(p - .5);
    const from = Math.max(attack, hold), env = t < attack ? 1e-4 * (v / 1e-4) ** (t / attack) : t < from ? v : v * (1e-4 / v) ** ((t - from) / Math.max(1e-3, duration - from));
    d[o + i] += w * env;
  }
}
// Roll each sound's noise from its name. A missing jump must sound the
// same made alone as it did in the middle of the whole bank.
let seed;
function white() {
  seed ^= seed << 13; seed ^= seed >>> 17; seed ^= seed << 5;
  return (seed >>> 0) / 2147483648 - 1;
}
// sfx.mjs noise
function noise(d, duration, { volume = .03, at = 0, from = 1800, to = 300 } = {}) {
  const n = Math.ceil(duration * SR), o = Math.round(at * SR), v = volume * MASTER, rise = Math.min(.002, duration / 4);
  let a = 0, b = 0;
  for (let i = 0; i < n && o + i < d.length; i++) {
    const t = i / SR, fc = from * (to / from) ** (t / duration), k = 1 - Math.exp(-2 * Math.PI * fc / SR);
    a += k * (white() - a); b += k * (a - b);
    const env = t < rise ? v * t / rise : v * (1e-4 / v) ** ((t - rise) / (duration - rise));
    d[o + i] += b * env * 1.6;
  }
}
// smash-sfx shot: the report at its level, through a 45 Hz highpass
function shot(d, grams, level) {
  const r = report(grams, 1.5, SR), g = SMASH * level * 1.8;
  let lo = 0; const k = 1 - Math.exp(-2 * Math.PI * 45 / SR);
  for (let i = 0; i < r.length && i < d.length; i++) { lo += k * (r[i] - lo); d[i] += (r[i] - lo) * g; }
}
const decoded = (file) => { const raw = execFileSync("ffmpeg", ["-v", "error", "-i", file, "-ac", "1", "-ar", String(SR), "-f", "f32le", "-"], { maxBuffer: 1 << 26 }); return new Float32Array(raw.buffer.slice(raw.byteOffset, raw.byteOffset + raw.length)); };
const rack = (file) => () => {
  const s = decoded(resolve(RAX, "sounds", file)), rate = 1.4, n = Math.min(Math.round(.28 * SR), Math.floor(s.length / rate)), d = buf(n / SR);
  for (let i = 0; i < n; i++) { const x = i * rate, j = Math.floor(x), f = x - j; d[i] = .22 * ((s[j] ?? 0) * (1 - f) + (s[j + 1] ?? 0) * f) * (i < .48 * n ? 1 : (n - i) / (.52 * n)); }
  return d;
};

const SOUNDS = {
  // guns
  "rax-smg": () => { const d = buf(.7); noise(d, .07, { volume: .065, from: 2700, to: 480 }); shot(d, 1.1, .32); return d; },
  "rax-smg-pipe": rack("pipes.mp3"),
  "rax-smg-grate": rack("grate.mp3"),
  "rax-pistol": () => { const d = buf(.9); noise(d, .035, { volume: .14, from: 5800, to: 1000 }); voice(d, 175, .055, { slide: .43, volume: .065 }); shot(d, 2.6, .39); return d; },
  "rax-shotgun": () => {
    const d = buf(1.2); voice(d, 120, .2, { slide: .3, volume: .02, type: "square" }); noise(d, .16, { volume: .02, from: 2400, to: 200 }); shot(d, 7, .8);
    noise(d, .05, { volume: .02, from: 1800, to: 900, at: .34 }); noise(d, .05, { volume: .024, from: 900, to: 2200, at: .46 }); return d;
  },
  "rax-rail": () => {
    const d = buf(1); noise(d, .045, { volume: .13, from: 7600, to: 1400 });
    voice(d, 2350, .16, { slide: .16, volume: .045, type: "square" }); voice(d, 980, .22, { slide: .18, volume: .08 });
    voice(d, 72, .2, { slide: .6, volume: .09, type: "sine" }); voice(d, 3150, .6, { slide: .82, volume: .016, type: "sine", at: .03 });
    voice(d, 3190, .55, { slide: .8, volume: .012, type: "sine", at: .05 }); shot(d, 4, .42); return d;
  },
  "rax-blast": () => { const d = buf(1.4); noise(d, .35, { volume: .05, from: 2400, to: 120 }); add(d, pulse(.4, 8, SR).samples, 0, SMASH); return d; },
  "rax-frag": () => { const d = buf(.3); noise(d, .15, { volume: .07, from: 1600, to: 160 }); return d; },
  "rax-ricochet": () => { const d = buf(.12); noise(d, .03, { volume: .03, from: 9000, to: 5000 }); voice(d, 1750, .05, { volume: .02, type: "sine" }); return d; },
  "rax-headshot": () => { const d = buf(.35); voice(d, 1200, .06, { volume: .04, type: "square" }); voice(d, 600, .25, { slide: .5, volume: .04, at: .04 }); return d; },
  // moves
  "rax-jump": () => { const d = buf(.2); voice(d, 190, .17, { type: "sine", slide: 2.7, sweep: .12, volume: .08 }); noise(d, .03, { volume: .02, from: 2600, to: 900 }); return d; },
  "rax-crouch": () => { const d = buf(.12); noise(d, .09, { volume: .03, from: 900, to: 220 }); voice(d, 120, .07, { volume: .02, type: "sine", slide: .6 }); return d; },
  "rax-stand": () => { const d = buf(.1); noise(d, .07, { volume: .02, from: 260, to: 800 }); voice(d, 90, .07, { volume: .02, type: "sine", slide: 1.5 }); return d; },
  "rax-slide": () => { const d = buf(.9); for (let k = 0; k < 6; k++) noise(d, .16, { at: k * .104, from: 640 + 290, to: 170, volume: .032 }); return d; },
  "rax-scuff": () => { const d = buf(.2); noise(d, .16, { from: 930, to: 170, volume: .032 }); return d; },
  "rax-flap": () => { const d = buf(.25); noise(d, .22, { volume: .026, from: 1500, to: 260 }); voice(d, 150, .16, { type: "sine", slide: .6, volume: .022 }); return d; },
  // the wrist watch: raised (out) and lowered (home), and the drone it becomes
  "rax-wrist-up": () => { const d = buf(.22); noise(d, .14, { from: 560, to: 1500, volume: .016 }); noise(d, .09, { at: .07, from: 900, to: 380, volume: .009 }); return d; },
  "rax-wrist-down": () => { const d = buf(.22); noise(d, .14, { from: 1300, to: 460, volume: .016 }); noise(d, .09, { at: .07, from: 900, to: 380, volume: .009 }); return d; },
  "rax-dock": () => { const d = buf(.25); voice(d, 155, .105, { slide: .48, volume: .085 }); noise(d, .2, { from: 2800, to: 600, volume: .01 }); voice(d, 1900, .03, { type: "square", slide: .6, volume: .012 }); noise(d, .018, { from: 3600, to: 1400, volume: .062 }); return d; },
  "rax-spin": () => {
    const d = buf(1.05);
    for (const [pitch, type] of [[115, "sawtooth"], [119, "triangle"]]) {
      let ph = 0; for (let i = 0; i < SR; i++) { const t = i / SR, hz = pitch * 3.2 ** Math.min(1, t / .48); ph += hz / SR; const p = ph % 1, w = type === "sawtooth" ? 2 * p - 1 : 1 - 4 * Math.abs(p - .5);
        const env = t < .24 ? .02 * MASTER * t / .24 : t < .62 ? .02 * MASTER : .02 * MASTER * (1e-4 / (.02 * MASTER)) ** ((t - .62) / .38); d[i] += w * env; }
    }
    noise(d, .7, { from: 460, to: 3100, volume: .018 }); return d;
  },
  "rax-vent": () => { const d = buf(.2); noise(d, .18, { from: 5700, to: 680, volume: .02 }); return d; },
  "rax-brake": () => { const d = buf(.5); voice(d, 380, .48, { type: "sawtooth", slide: .34, volume: .048 }); noise(d, .32, { from: 2450, to: 420, volume: .052 }); return d; },
};

// ── the wrist drone's voice ──
const say = (phones) => resample(renderPhones(phones, SPOKEN, { chirp: 1 }), SPOKEN);
const sungLine = async (words) => resample(joinSung(await Promise.all(words.map(([p, m, ms]) => sing(p, m, ms)))), SPOKEN);
const asWords = (phones) => phones.split("|").map((p, i) => [p.trim(), i % 2 ? 76 : 72, 260 + 60 * p.trim().split(/\s+/).length]);

const own = []; // --say "name=arpabet"
for (let i = 2; i < process.argv.length; i++) if (process.argv[i] === "--say") { const [name, phones] = process.argv[++i].split("="); own.push([name.trim().replace(/\s+/g, "-"), phones.trim()]); }
for (const [line, [, phones]] of [...Object.entries(LINES), ...own.map(([n, p]) => [n, [n, p]])]) {
  SOUNDS[`voice-${line}`] = () => say(phones);
  SOUNDS[`sung-${line}`] = () => sungLine(SONGS[line] ?? asWords(phones));
}

mkdirSync(OUT, { recursive: true });
const missing = process.argv.includes("--missing");
for (const [name, make] of Object.entries(SOUNDS)) {
  const file = resolve(OUT, `${name}.wav`);
  if (missing && existsSync(file)) continue;
  seed = 2166136261;
  for (const c of name) seed = Math.imul(seed ^ c.charCodeAt(0), 16777619);
  seed ||= 1;
  let d;
  try { d = await Promise.resolve(make()); } catch (e) {
    if (e.status === 75) process.exit(75);
    console.log(`${name}: skipped (${e.message})`); continue;
  }
  if (!d?.length) { console.log(`${name}: skipped (silent)`); continue; }
  let peak = 0; for (const x of d) peak = Math.max(peak, Math.abs(x));
  const g = peak > 0 ? .89 / peak : 1; // (normalised to −1 dBFS: the track sets every sound's level itself)
  const pcm = Buffer.alloc(d.length * 2);
  for (let i = 0; i < d.length; i++) pcm.writeInt16LE(Math.round(Math.max(-1, Math.min(1, d[i] * g)) * 32767), i * 2);
  const h = Buffer.alloc(44);
  h.write("RIFF", 0); h.writeUInt32LE(36 + pcm.length, 4); h.write("WAVE", 8); h.write("fmt ", 12); h.writeUInt32LE(16, 16); h.writeUInt16LE(1, 20); h.writeUInt16LE(1, 22);
  h.writeUInt32LE(SR, 24); h.writeUInt32LE(SR * 2, 28); h.writeUInt16LE(2, 32); h.writeUInt16LE(16, 34); h.write("data", 36); h.writeUInt32LE(pcm.length, 40);
  const tmp = file + "." + process.pid;
  try {
    writeFileSync(tmp, Buffer.concat([h, pcm]));
    renameSync(tmp, file);
  } finally { rmSync(tmp, { force: true }); }
  console.log(`${name.padEnd(22)} ${(d.length / SR).toFixed(2)} s`);
}
