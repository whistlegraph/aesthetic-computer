#!/usr/bin/env node
// @jeffrey's can.m4a. One take, 48 kHz mono. Keep the recording out of git.
// node pop/gundrum/bin/gunrunmicro-can.mjs <can.m4a>
import { spawnSync } from "node:child_process";
import { existsSync, mkdirSync, mkdtempSync, renameSync, rmSync } from "node:fs";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const src = process.argv[2], dir = resolve(dirname(fileURLToPath(import.meta.url)), "../assets/can");
if (!src) throw new Error("supply the original can recording");
const out = join(dir, "open.wav"), sr = 48000;
if (existsSync(out)) throw new Error(out + " already exists");
function run(args, input) {
  const p = spawnSync("ffmpeg", ["-nostdin", "-v", "error", "-xerror", ...args], { input, maxBuffer: 8 << 20 });
  if (p.status === 75) { process.stderr.write(p.stderr); process.exit(75); }
  if (p.status !== 0) throw p.error ?? new Error(p.stderr.toString());
  return p.stdout;
}

// The raw decode peaks at +6.42 dBFS. Keep the headroom
// until the three clip gains are in. The joins fall in the quiet gaps.
const raw = run(["-i", src, "-ac", "1", "-ar", String(sr), "-af", "aformat=sample_fmts=fltp,highpass=f=100:p=2", "-f", "f32le", "-"]);
const x = new Float32Array(raw.buffer, raw.byteOffset, raw.length / 4);
const start = 3.72, end = 4.90;
const take = x.subarray(start * sr, Math.round(end * sr));
const ramp = (t, a, b) => .5 - .5 * Math.cos(Math.PI * Math.max(0, Math.min(1, (t - a) / (b - a))));
const peaks = [0, 0, 0];
for (let i = 0; i < take.length; i++) {
  const t = start + i / sr;
  const gain = 2.5 - 11.7 * ramp(t, 4.07, 4.14) + 7.7 * ramp(t, 4.35, 4.42);
  take[i] *= 10 ** (gain / 20) * ramp(t, start, start + .01) * ramp(t, end, end - .06);
  const k = t < 4.14 ? 0 : t < 4.42 ? 1 : 2;
  peaks[k] = Math.max(peaks[k], Math.abs(take[i]));
}
if (take.length !== Math.round((end - start) * sr) || peaks.some((v) => !(v > .2 && v < .87)))
  throw new Error("expected the tab, crack and click of the 14.27 s take");
mkdirSync(dir, { recursive: true });
const tmp = mkdtempSync(join(dir, "cut-"));
try {
  const wav = join(tmp, "open.wav");
  run(["-f", "f32le", "-ac", "1", "-ar", String(sr), "-i", "-", "-c:a", "pcm_s24le", wav],
    Buffer.from(take.buffer, take.byteOffset, take.byteLength));
  renameSync(wav, out);
  console.log(out, peaks.map((v) => (20 * Math.log10(v)).toFixed(1) + " dBFS").join(" · "));
} finally { rmSync(tmp, { recursive: true, force: true }); }

