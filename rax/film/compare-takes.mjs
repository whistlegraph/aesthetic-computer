// 🔬 Two recordings of a film (shoot.mjs --record: a .raxrec, every frame's draws as data) side by side, frame by
// frame. The same models in the same places under the same camera means the same picture, up to the rasteriser:
// a take drawn offline on a box with no GPU (--offline) checked against one drawn on a GPU, or any two takes of a film.
//
//   node rax/film/compare-takes.mjs a.raxrec b.raxrec [--epsilon 0.002] [--by-time] [--show N]
//
// A draw is a model (known by its corners: meshes/<id>.bin, since a model's number is the order it was first drawn in
// that take) at a place (x y z yaw pitch scale roll). Each frame's draws are matched as a set, three ways: the same model
// at the same place (within epsilon); the same place with other corners (a body posed each frame: its pose moved);
// or nothing there (a particle, a thing drawn in one take only). The verdict is the share of draws matched over the film.
// --by-time matches each frame of the first take with the second's nearest in time (a GPU page at its display's rate
// against a lockstep take at the film's); --show N prints frame N's unmatched draws.
import { createReadStream, readdirSync, readFileSync } from 'node:fs';
import { createInterface } from 'node:readline';
import { join } from 'node:path';
import { createHash } from 'node:crypto';

const [a, b, ...flags] = process.argv.slice(2);
if (!a || !b) { console.error('usage: compare-takes.mjs a.raxrec b.raxrec [--epsilon 0.002] [--by-time] [--show N]'); process.exit(2); }
const flag = (name, fallback) => (flags.includes(name) ? Number(flags[flags.indexOf(name) + 1]) : fallback);
const epsilon = flag('--epsilon', 0.002), show = flag('--show', -1);
async function frames(dir) {
  const out = [];
  for await (const line of createInterface({ input: createReadStream(join(dir, 'frames.jsonl')), crlfDelay: Infinity })) if (line.trim()) out.push(JSON.parse(line));
  return out;
}
const meshHashes = (dir) => { const m = new Map(); for (const f of readdirSync(join(dir, 'meshes'))) m.set(Number(f.replace(/\.bin$/, '')), createHash('sha1').update(readFileSync(join(dir, 'meshes', f))).digest('hex')); return m; };
const percentile = (xs, k) => { const s = [...xs].sort((x, y) => x - y); return s.length ? s[Math.min(s.length - 1, Math.floor(k * s.length))] : 0; };
let [A, B] = await Promise.all([frames(a), frames(b)]);
const [HA, HB] = [meshHashes(a), meshHashes(b)];
if (flags.includes('--by-time') && A[0]?.t != null && B[0]?.t != null) {
  const t0 = A[0].t, picked = [];
  // The second take's clock is slid (within ±3 s, by the frame) to where the two cameras agree best: the roll lands on a frame of each.
  let u0 = B[0].t, bestMedian = Infinity;
  const eyeAt = (f) => f.camera?.eye;
  const medianEye = (shift) => { const ds = []; let j = 0; for (let i = 0; i < A.length; i += 7) { const t = A[i].t - t0; while (j + 1 < B.length && Math.abs(B[j + 1].t - B[0].t - shift - t) <= Math.abs(B[j].t - B[0].t - shift - t)) j++; const e = eyeAt(A[i]), g = eyeAt(B[j]); if (e && g) ds.push(Math.max(Math.abs(e.x - g.x), Math.abs(e.y - g.y), Math.abs(e.z - g.z))); } return percentile(ds, 0.5); };
  for (let shift = -3000; shift <= 3000; shift += 1000 / 60) { const m = medianEye(shift); if (m < bestMedian) { bestMedian = m; u0 = B[0].t + shift; } }
  console.log(`the second take's clock slid ${((u0 - B[0].t) / 1000).toFixed(3)} s for the cameras to agree (median ${bestMedian.toFixed(4)} m)`);
  let j = 0;
  for (const f of A) { const t = f.t - t0; while (j + 1 < B.length && Math.abs(B[j + 1].t - u0 - t) <= Math.abs(B[j].t - u0 - t)) j++; picked.push(B[j]); }
  B = picked;
  console.log(`matched by time: ${A.length} frames of the first against the nearest of the second`);
}
const n = Math.min(A.length, B.length);
const near = (p, q) => { let d = 0; for (let j = 1; j < 8; j++) d = Math.max(d, Math.abs((p[j] || 0) - (q[j] || 0))); return d; };
let total = 0, same = 0, posed = 0, only = 0, identical = 0;
const perFrame = [], cameraDiffs = [];
for (let i = 0; i < n; i++) {
  const x = A[i].draws.map((d) => [HA.get(d[0]) || `?${d[0]}`, ...d.slice(1)]), y = B[i].draws.map((d) => [HB.get(d[0]) || `?${d[0]}`, ...d.slice(1)]);
  const free = new Set(y.keys());
  let fSame = 0, fPosed = 0;
  const unmatched = [];
  // The same model at the same place first; then the same place with other corners.
  for (const pass of [0, 1]) for (let k = 0; k < x.length; k++) {
    if (x[k].taken) continue;
    let best = -1, bestD = Infinity;
    for (const j of free) { if (pass === 0 && y[j][0] !== x[k][0]) continue; const d = near(x[k], y[j]); if (d < bestD) { bestD = d; best = j; } }
    if (best >= 0 && bestD <= epsilon) { free.delete(best); x[k].taken = true; if (pass === 0) fSame++; else fPosed++; }
  }
  for (let k = 0; k < x.length; k++) if (!x[k].taken) unmatched.push(x[k]);
  const fOnly = unmatched.length + free.size; // (in one take only: of the first, then of the second)
  total += x.length + y.length; same += 2 * fSame; posed += 2 * fPosed; only += fOnly;
  if (fSame === x.length && x.length === y.length) identical++;
  perFrame.push(fOnly / Math.max(1, x.length + y.length));
  const ce = A[i].camera?.eye, cf = B[i].camera?.eye;
  if (ce && cf) cameraDiffs.push(Math.max(Math.abs(ce.x - cf.x), Math.abs(ce.y - cf.y), Math.abs(ce.z - cf.z)));
  if (i === show) {
    console.log(`frame ${i}: ${x.length} draws in ${a}, ${y.length} in ${b}: ${fSame} the same, ${fPosed} the same place with other corners`);
    for (const d of unmatched.slice(0, 20)) console.log(`  only in ${a}: ${d[0].slice(0, 8)} ${d.slice(1).map((v) => Number(v).toFixed(3)).join(' ')}`);
    for (const j of [...free].slice(0, 20)) console.log(`  only in ${b}: ${y[j][0].slice(0, 8)} ${y[j].slice(1).map((v) => Number(v).toFixed(3)).join(' ')}`);
  }
}
const pct = (k) => `${((k / Math.max(1, total)) * 100).toFixed(2)}%`;
console.log(`${a}: ${A.length} frames · ${b}: ${B.length} frames · compared ${n}`);
console.log(`draws: ${pct(same)} the same model at the same place · ${pct(posed)} the same place, posed differently · ${pct(only)} in one take only`);
console.log(`frames identical: ${identical}/${n} · a frame's share of draws in one take only: median ${(percentile(perFrame, 0.5) * 100).toFixed(2)}%, 95th ${(percentile(perFrame, 0.95) * 100).toFixed(2)}%, worst ${(Math.max(0, ...perFrame) * 100).toFixed(2)}% (frame ${perFrame.indexOf(Math.max(...perFrame))})`);
if (cameraDiffs.length) console.log(`camera eye: median ${percentile(cameraDiffs, 0.5).toFixed(4)} m, 95th ${percentile(cameraDiffs, 0.95).toFixed(4)} m, worst ${Math.max(...cameraDiffs).toFixed(3)} m (frame ${cameraDiffs.indexOf(Math.max(...cameraDiffs))})`);
process.exit(identical === n && A.length === B.length ? 0 : 1);
