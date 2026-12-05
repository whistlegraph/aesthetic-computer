#!/usr/bin/env node
// rubik-preview.mjs — drums-only render of rubik.mjs with real samples.
//
//   node pop/imab/bin/rubik-preview.mjs              bars 8–40 → out/imab-rubik-preview.{wav,mp3}
//   node pop/imab/bin/rubik-preview.mjs 8 96 arc     bars 8–95 → out/imab-rubik-arc-preview.{wav,mp3}
//
// Every hit comes from rubikBar (kick included: no plain four on the floor
// is added). A 52 Hz thump sits under each kick for context, as hitbaker's
// does. Snare/clap/rim/ghost/toms are low-passed at 3.8 kHz (the house fix),
// hats and ride at 7 kHz, the shaker at 6 kHz, and the bus is soft-clipped
// and peaked at −1 dBFS.
import { spawnSync } from "node:child_process";
import { mkdirSync, writeFileSync, unlinkSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { rubikBar, describeBar } from "./rubik.mjs";

const HERE = dirname(fileURLToPath(import.meta.url));
const REPO = resolve(HERE, "../../..");
const OUT = resolve(HERE, "../out");
const SR = 48_000, BPM = 124, BEAT = 60 / BPM, BAR = 4 * BEAT;

const [from = 8, toArg, tag] = process.argv.slice(2);
const A = +from, B = toArg ? +toArg : 41;           // bars [A, B)
const name = tag ? `imab-rubik-${tag}-preview` : "imab-rubik-preview";

// ── samples: ffmpeg → f32 mono 48 kHz, peak-normalized ────────────────
const cache = new Map();
const load = (rel) => {
  if (cache.has(rel)) return cache.get(rel);
  const r = spawnSync("ffmpeg", ["-v", "error", "-i", resolve(REPO, rel), "-ac", "1", "-ar", String(SR), "-f", "f32le", "-"], { maxBuffer: 1 << 28 });
  if (r.status !== 0) throw new Error(`ffmpeg failed on ${rel}`);
  const y = new Float32Array(r.stdout.buffer.slice(r.stdout.byteOffset, r.stdout.byteOffset + r.stdout.length));
  let pk = 0; for (const v of y) pk = Math.max(pk, Math.abs(v));
  if (pk) for (let i = 0; i < y.length; i++) y[i] /= pk;
  cache.set(rel, y);
  return y;
};
const lp2 = (y, hz) => {         // two one-poles, 12 dB/oct, like hitbaker's darken
  const a = 1 - Math.exp(-2 * Math.PI * hz / SR), z = new Float32Array(y.length);
  let p = 0, q = 0;
  for (let j = 0; j < y.length; j++) { p += a * (y[j] - p); q += a * (p - q); z[j] = q; }
  return z;
};
const shaped = new Map();
const sample = (h) => {
  const key = `${h.sample}|${h.voice}|${h.hold}`;
  if (shaped.has(key)) return shaped.get(key);
  let y = load(h.sample);
  const n = Math.min(y.length, Math.floor(h.hold * SR)), fade = Math.min(n, Math.floor(0.03 * SR));
  y = y.slice(0, n);
  for (let j = 0; j < fade; j++) y[n - 1 - j] *= j / fade;
  if (h.dark) y = lp2(y, 3800);
  else if (h.voice === "hat" || h.voice === "open" || h.voice === "pedal" || h.voice === "crash") y = lp2(y, 7000);
  else if (h.voice === "shaker" || h.voice === "brush") y = lp2(y, 6000);
  shaped.set(key, y);
  return y;
};
const THUMP = (() => {
  const n = Math.floor(0.24 * SR), th = new Float32Array(n);
  for (let j = 0; j < n; j++) {
    const t = j / SR;
    th[j] = Math.sin(2 * Math.PI * 52 * t - 0.6 * Math.exp(-t / 0.02)) * Math.min(t / 0.004, 1) * Math.exp(-t / 0.085);
  }
  return th;
})();

// ── stereo placement (gain L, gain R) ─────────────────────────────────
const PAN = { kick: 0, back: 0, ghost: -0.1, rim: 0.15, hat: 0.3, open: 0.3, pedal: 0.25, shaker: 0, tomHi: -0.25, tomLo: 0.3, brush: -0.3, crash: -0.2 };
const NT = Math.ceil(((B - A) * BAR + 2.5) * SR);
const L = new Float32Array(NT), R = new Float32Array(NT);
const put = (y, t, g, pan) => {
  const a = Math.floor(t * SR), gl = g * Math.cos((pan + 1) * Math.PI / 4) * Math.SQRT2, gr = g * Math.sin((pan + 1) * Math.PI / 4) * Math.SQRT2;
  for (let j = 0; j < y.length && a + j < NT; j++) { if (a + j < 0) continue; L[a + j] += y[j] * gl; R[a + j] += y[j] * gr; }
};

let count = 0;
for (let bar = A; bar < B; bar++) {
  console.log(describeBar(bar));
  for (const h of rubikBar(bar)) {
    const t = (bar - A) * BAR + h.beat * BEAT;
    // the shaker alternates sides by sixteenth, as hitbaker's shakl/shakr do
    const pan = h.voice === "shaker" ? (Math.round(h.beat * 4) % 2 ? -0.5 : 0.5) : PAN[h.voice] ?? 0;
    put(sample(h), t, h.gain, pan);
    if (h.voice === "kick") put(THUMP, t, 0.7 * h.gain, 0);
    count++;
  }
}

// ── soft clip, peak −1 dBFS, write ────────────────────────────────────
let pk = 0;
for (let i = 0; i < NT; i++) { L[i] = Math.tanh(L[i] * 1.2); R[i] = Math.tanh(R[i] * 1.2); pk = Math.max(pk, Math.abs(L[i]), Math.abs(R[i])); }
const g = pk ? 0.891 / pk : 1;
const inter = new Float32Array(NT * 2);
for (let i = 0; i < NT; i++) { inter[2 * i] = L[i] * g; inter[2 * i + 1] = R[i] * g; }
mkdirSync(OUT, { recursive: true });
const raw = resolve(OUT, `${name}.f32`), wav = resolve(OUT, `${name}.wav`), mp3 = resolve(OUT, `${name}.mp3`);
writeFileSync(raw, Buffer.from(inter.buffer));
const ff = (args) => { const r = spawnSync("ffmpeg", ["-v", "error", "-y", ...args], { stdio: "inherit" }); if (r.status !== 0) throw new Error("ffmpeg encode failed"); };
ff(["-f", "f32le", "-ar", String(SR), "-ac", "2", "-i", raw, "-c:a", "pcm_s24le", wav]);
ff(["-i", wav, "-c:a", "libmp3lame", "-b:a", "256k", mp3]);
unlinkSync(raw);
console.log(`\n${count} hits · bars ${A}–${B - 1} · ${((B - A) * BAR).toFixed(1)} s → ${mp3}`);
