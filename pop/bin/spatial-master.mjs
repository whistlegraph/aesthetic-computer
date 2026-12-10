#!/usr/bin/env node
// spatial-master.mjs — a spatial master from a track's stems, the house way (after
// pop/aesthetina/bin/master.mjs, without its elastic field or stem chains, for any lane).
//
//   1. spatial: each stem is played on a pair of virtual speakers at ±az degrees through the measured
//      KEMAR head (fedac/native/tools/hrir), and that image is blended with the dry stem (`mix`: 0 is the
//      stem as it was, 1 is all head) so the low end and the punch stay put. A stem with an `orbit`
//      travels: its pair circles the head once every `bars` bars. A stem with no place is left dry.
//   2. law: pop/notespatial/bin/master.sh — 20 Hz high-pass, bass mono under 120 Hz, one static gain,
//      a 4× oversampled true-peak limiter. The gain is found by measuring, twice.
//
//   node pop/bin/spatial-master.mjs --stems=<dir> --out=<base> --place=<place.json> [--bar=2] [--lufs=-10] [--ceiling=-2] [--polish=<ffmpeg -af>]
//   --polish: an equaliser for the whole print, between the head and the law (gunrunmicro's release:
//   presence and air); without it the print goes to the law as it always has
//   place.json: { "<stem>": { "az": 40, "el": 0, "mix": 0.5, "gain": 0, "orbit": { "bars": 8, "dir": 1 } }, ... }
//   → <base>.flac (24-bit, 44.1 kHz), <base>.mp3 (320 k), <base>.json (the places and what was measured)
import { readFileSync, writeFileSync, readdirSync, mkdirSync } from "node:fs";
import { execFileSync, spawnSync } from "node:child_process";
import { join, dirname, basename } from "node:path";
import { fileURLToPath } from "node:url";

const HERE = dirname(fileURLToPath(import.meta.url)), ROOT = join(HERE, "..", "..");
const arg = (k, d) => process.argv.find((a) => a.startsWith(`--${k}=`))?.split("=").slice(1).join("=") ?? d;
const STEMS = arg("stems"), OUT = arg("out"), PLACE = JSON.parse(readFileSync(arg("place"), "utf8"));
const BAR = Number(arg("bar", 2)), LUFS = Number(arg("lufs", -10)), CEIL = Number(arg("ceiling", -2)), POLISH = arg("polish"), SR = 44100;
if (!STEMS || !OUT) throw new Error("--stems and --out are needed");
mkdirSync(dirname(OUT), { recursive: true });

// a stem at the head's rate, whatever rate it was written at
function readStem(file) {
  const raw = execFileSync("ffmpeg", ["-v", "error", "-i", file, "-f", "f32le", "-ac", "2", "-ar", String(SR), "-"], { maxBuffer: 1 << 30 });
  const x = new Float32Array(raw.buffer.slice(raw.byteOffset, raw.byteOffset + (raw.length & ~7))), n = x.length >> 1;
  const L = new Float32Array(n), R = new Float32Array(n);
  for (let i = 0; i < n; i++) { L[i] = x[2 * i]; R[i] = x[2 * i + 1]; }
  return { L, R, n };
}

// the head: measured KEMAR, energy-equalised per direction
const idx = JSON.parse(readFileSync(join(ROOT, "fedac/native/tools/hrir/kemar-compact.json"), "utf8"));
const raw = readFileSync(join(ROOT, "fedac/native/tools/hrir/kemar-compact.bin")), taps = idx.taps, HR = new Map();
function hrir(azDeg, elDeg) {
  const key = `${Math.round(azDeg)}|${elDeg}`;
  if (HR.has(key)) return HR.get(key);
  const ring = idx.elevations.reduce((b, e) => (Math.abs(e.el - elDeg) < Math.abs(b.el - elDeg) ? e : b));
  let az = ((azDeg % 360) + 360) % 360, swap = false;
  if (az > 180) { az = 360 - az; swap = true; }
  const a = ring.azimuths.reduce((b, c) => (Math.abs(c.az - az) < Math.abs(b.az - az) ? c : b));
  const Lr = new Float32Array(taps), Rr = new Float32Array(taps);
  for (let i = 0; i < taps; i++) { Lr[i] = raw.readInt16LE(a.off + i * 2) / 32768; Rr[i] = raw.readInt16LE(a.off + taps * 2 + i * 2) / 32768; }
  let e = 0; for (let i = 0; i < taps; i++) e += Lr[i] * Lr[i] + Rr[i] * Rr[i];
  const g = Math.sqrt(1.84 / e) / Math.SQRT2;   // two speakers per stem: keep the level
  for (let i = 0; i < taps; i++) { Lr[i] *= g; Rr[i] *= g; }
  const out = swap ? [Rr, Lr] : [Lr, Rr];
  HR.set(key, out);
  return out;
}
// Hann blocks (50 % overlap), each convolved with the direction the pair has at that moment, so an orbit glides
function placeAdd(s, p, L, R) {
  const H = 1024, W = 2 * H, win = new Float32Array(W), N = s.n, bl = new Float32Array(W), br = new Float32Array(W);
  for (let i = 0; i < W; i++) win[i] = 0.5 - 0.5 * Math.cos((2 * Math.PI * i) / W);
  const per = p.orbit ? p.orbit.bars * BAR * SR : 0, dir = p.orbit?.dir ?? 1;
  for (let b0 = -H; b0 < N; b0 += H) {
    const turn = per ? dir * 360 * ((b0 + H) / per) : 0;
    const [lL, lR] = hrir(turn - p.az, p.el ?? 0), [rL, rR] = hrir(turn + p.az, p.el ?? 0);
    let any = false;
    for (let i = 0; i < W; i++) { const j = b0 + i, ok = j >= 0 && j < N; bl[i] = ok ? s.L[j] * win[i] : 0; br[i] = ok ? s.R[j] * win[i] : 0; any ||= bl[i] !== 0 || br[i] !== 0; }
    if (!any) continue;
    for (let i = 0; i < W; i++) {
      const j = b0 + i, xl = bl[i] * p.mix, xr = br[i] * p.mix;
      if (j < 0 || (xl === 0 && xr === 0)) continue;
      const lim = Math.min(taps, N - j);
      for (let k = 0; k < lim; k++) { L[j + k] += xl * lL[k] + xr * rL[k]; R[j + k] += xl * lR[k] + xr * rR[k]; }
    }
  }
}

// 1 · spatial
const names = readdirSync(STEMS).filter((f) => f.endsWith(".wav")).map((f) => f.slice(0, -4));
let N = 0, L, R; const placed = {};
for (const name of names) {
  const p = { az: 0, el: 0, mix: 0, gain: 0, ...(PLACE[name] ?? {}) }, s = readStem(join(STEMS, `${name}.wav`)), g = 10 ** (p.gain / 20), t0 = Date.now();
  if (!N) { N = s.n; L = new Float32Array(N); R = new Float32Array(N); }
  if (g !== 1) for (let i = 0; i < s.n; i++) { s.L[i] *= g; s.R[i] *= g; }
  const dry = 1 - p.mix;
  for (let i = 0; i < Math.min(N, s.n); i++) { L[i] += s.L[i] * dry; R[i] += s.R[i] * dry; }
  if (p.mix > 0) placeAdd(s, p, L, R);
  placed[name] = p;
  console.log(`  ${name.padEnd(8)} ${p.mix ? `±${p.az}° el ${p.el}° · ${Math.round(p.mix * 100)}% head${p.orbit ? ` · round the head every ${p.orbit.bars} bars` : ""}` : "dry, centre"} (${((Date.now() - t0) / 1000).toFixed(1)} s)`);
}
let bad = 0; for (let i = 0; i < N; i++) if (!Number.isFinite(L[i]) || !Number.isFinite(R[i])) bad++;
if (bad) throw new Error(`${bad} samples are not finite`);
let print = `${OUT}.spatial.wav`;
{
  const wav = Buffer.alloc(44 + N * 8);
  wav.write("RIFF", 0); wav.writeUInt32LE(36 + N * 8, 4); wav.write("WAVEfmt ", 8); wav.writeUInt32LE(16, 16);
  wav.writeUInt16LE(3, 20); wav.writeUInt16LE(2, 22); wav.writeUInt32LE(SR, 24); wav.writeUInt32LE(SR * 8, 28);
  wav.writeUInt16LE(8, 32); wav.writeUInt16LE(32, 34); wav.write("data", 36); wav.writeUInt32LE(N * 8, 40);
  for (let i = 0; i < N; i++) { wav.writeFloatLE(L[i], 44 + i * 8); wav.writeFloatLE(R[i], 48 + i * 8); }
  writeFileSync(print, wav);
}

if (POLISH) {
  const polished = `${OUT}.polished.wav`;
  execFileSync("ffmpeg", ["-v", "error", "-y", "-i", print, "-af", POLISH, "-c:a", "pcm_f32le", polished]);
  print = polished;
  console.log(`  polish   ${POLISH}`);
}

// 2 · law: one static gain, found by measuring
const loud = (file) => {
  const r = spawnSync("ffmpeg", ["-hide_banner", "-nostats", "-i", file, "-af", "ebur128=peak=true", "-f", "null", "-"], { encoding: "utf8", maxBuffer: 1 << 28 });
  const sum = r.stderr.slice(r.stderr.lastIndexOf("Summary"));
  return { lufs: Number(sum.match(/I:\s+(-?[\d.]+)/)[1]), lra: Number(sum.match(/LRA:\s+(-?[\d.]+)/)[1]), truePeak: Number(sum.match(/Peak:\s+(-?[\d.]+)/)[1]) };
};
const law = (gain) => { execFileSync("bash", [join(HERE, "../notespatial/bin/master.sh"), print, gain.toFixed(2), `${OUT}.flac`, String(CEIL)], { stdio: ["ignore", "ignore", "inherit"] }); return loud(`${OUT}.flac`); };
const before = loud(print);
let gain = LUFS - before.lufs, after = law(gain);
for (let pass = 0; pass < 3 && Math.abs(after.lufs - LUFS) > 0.2; pass++) { gain += LUFS - after.lufs; after = law(gain); }
execFileSync("ffmpeg", ["-v", "error", "-y", "-i", `${OUT}.flac`, "-b:a", "320k", `${OUT}.mp3`]);
// how much the image leans on the side channel, and what a mono phone speaker loses
const mono = spawnSync("ffmpeg", ["-hide_banner", "-nostats", "-i", `${OUT}.flac`, "-af", "pan=mono|c0=0.5*c0+0.5*c1,ebur128", "-f", "null", "-"], { encoding: "utf8", maxBuffer: 1 << 28 }).stderr;
const monoLufs = Number(mono.slice(mono.lastIndexOf("Summary")).match(/I:\s+(-?[\d.]+)/)[1]);
const report = { stems: basename(STEMS), placed, ...(POLISH ? { polish: POLISH } : {}), barSeconds: BAR, print: before, gainDb: +gain.toFixed(2), master: after, monoLossDb: +(after.lufs - monoLufs).toFixed(1), target: { lufs: LUFS, ceiling: CEIL } };
writeFileSync(`${OUT}.json`, JSON.stringify(report, null, 1) + "\n");
console.log(`  → ${OUT}.flac · ${after.lufs} LUFS · ${after.truePeak} dBTP · LRA ${after.lra} · mono loss ${report.monoLossDb} dB (gain ${gain.toFixed(1)} dB)`);
