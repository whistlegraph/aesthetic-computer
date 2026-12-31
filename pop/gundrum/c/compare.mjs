#!/usr/bin/env node
// node pop/gundrum/c/compare.mjs ref/rax test/rax
// Base names include both the preview and its stems-<base>/ directory.
import { openSync, readSync, closeSync, readdirSync, existsSync, fstatSync } from "node:fs";
import { resolve, basename, dirname } from "node:path";

function pair(file) {
  const fd = openSync(file, "r"), h = Buffer.alloc(44);
  readSync(fd, h);
  const fmt = h.readUInt16LE(20), stride = h.readUInt16LE(32), size = h.readUInt32LE(40);
  if (h.toString("ascii", 36, 40) !== "data" || h.readUInt16LE(22) !== 2 || h.readUInt32LE(24) !== 48000 ||
      !((fmt === 1 && stride === 6) || (fmt === 3 && stride === 8)) || size !== fstatSync(fd).size - 44 || size % stride)
    throw new Error("expected a gunrunmicro WAV " + file);
  const raw = Buffer.alloc(32768 * 4), block = new Float32Array(raw.buffer, raw.byteOffset, 32768);
  function read(n) {
    if (readSync(fd, raw, 0, n * stride) !== n * stride) throw new Error("short block " + file);
    if (fmt === 1) for (let i = 2 * n - 1; i >= 0; i--) block[i] = raw.readIntLE(i * 3, 3) / 8388608;
    return block;
  }
  return { n: size / stride, fmt, read, close: () => closeSync(fd) };
}
const db = (v) => v ? (10 * Math.log10(v)).toFixed(2) : "−∞";
function compare(label, left, right) {
  const a = pair(left), b = pair(right);
  if (a.n !== b.n || a.fmt !== b.fmt || !a.n) throw new Error("format or length mismatch " + label);
  let delta = 0, energy = 0, peak = 0, at = 0, first = -1, changed = 0;
  for (let start = 0; start < a.n; start += 16384) {
    const n = Math.min(16384, a.n - start), x = a.read(n), y = b.read(n);
    for (let i = 0; i < 2 * n; i++) {
      const d = x[i] - y[i];
      delta += d * d;
      energy += x[i] * x[i];
      if (d !== 0) {
        if (!changed++) first = start + (i >> 1);
        if (Math.abs(d) > peak) { peak = Math.abs(d); at = start + (i >> 1); }
      }
    }
  }
  a.close(); b.close();
  if (!Number.isFinite(delta + energy)) throw new Error("non-finite " + label);
  const rms = db(delta / (2 * a.n)), relative = energy ? db(delta / energy) : "silent";
  console.log(`${label.padEnd(10)} ${a.n} frames  ${rms} dBFS RMS  ${relative} dB ref  ${db(peak ** 2)} dBFS peak` +
    (changed ? ` at ${at}  first ${first}  ${changed} changed` : "  exact"));
  if (changed && (process.argv.includes("--exact") || delta >= energy * 1e-10)) process.exitCode = 1;
}
const [ref, test] = process.argv.slice(2);
if (!test) throw new Error("compare.mjs <js-base> <c-base> [--exact]");
const stems = (s) => resolve(dirname(s), "stems-" + basename(s));
if (existsSync(ref + ".wav") || existsSync(test + ".wav")) compare("preview", ref + ".wav", test + ".wav");
const names = (dir) => readdirSync(stems(dir)).filter((f) => f.endsWith(".wav")).sort();
const a = names(ref), b = names(test);
if (!a.length || a.join() !== b.join()) throw new Error("missing or different stems");
for (const f of a) compare(f, resolve(stems(ref), f), resolve(stems(test), f));
