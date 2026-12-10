#!/usr/bin/env node
// seams.mjs — what happens at each chapter door, measured in a print or a
// master: short-term loudness over the 3 s before and after the downbeat, the
// jump between them, the quietest momentary loudness within 1.5 s either side
// (and where), and how long the 6 s around the door sits under −40 LUFS.
// With two files, a row each, so an A/B reads door by door.
//   node pop/notespatial/bin/seams.mjs <a.flac> [b.flac]
import { readFileSync } from 'node:fs';
import { spawnSync } from 'node:child_process';
import { basename } from 'node:path';

const score = JSON.parse(readFileSync(new URL('../../../fedac/native/scores/notespatial-native.nsscore', import.meta.url), 'utf8'));
const files = process.argv.slice(2);
// ebur128's frame log, every 100 ms: [t, momentary (400 ms), short-term (3 s)]
const frames = f => [...spawnSync('ffmpeg', ['-hide_banner', '-nostats', '-v', 'verbose', '-i', f, '-af', 'ebur128=framelog=verbose', '-f', 'null', '-'], { encoding: 'utf8', maxBuffer: 1 << 28 })
  .stderr.matchAll(/t:\s*([\d.]+)\s+TARGET.*?M:\s*(-?[\d.]+)\s+S:\s*(-?[\d.]+)/g)].map(m => [+m[1], +m[2], +m[3]]);
const logs = files.map(frames);
const at = (rows, t) => rows[Math.max(0, Math.min(rows.length - 1, Math.round(t * 10) - 1))];
const name = m => m.name.split(' · ')[0];
console.log('door      time    file                          S before  S after   jump   M min (at)    under −40');
for (let k = 1; k < score.movements.length; k++) {
  const T = score.movements[k].t0, door = `${name(score.movements[k - 1])}→${name(score.movements[k])}`;
  logs.forEach((rows, i) => {
    const before = at(rows, T)[2], after = at(rows, T + 3)[2];
    const near = rows.filter(r => r[0] >= T - 1.5 && r[0] <= T + 1.5), low = near.reduce((a, b) => b[1] < a[1] ? b : a);
    const quiet = rows.filter(r => r[0] >= T - 3 && r[0] <= T + 3 && r[1] < -40).length / 10;
    const clock = `${Math.floor(T / 60)}:${(T % 60).toFixed(1).padStart(4, '0')}`;
    console.log(`${(i ? '' : door).padEnd(9)} ${i ? '' : clock.padStart(6)}${i ? '      ' : ''}  ${basename(files[i]).slice(0, 28).padEnd(28)} ${before.toFixed(1).padStart(8)} ${after.toFixed(1).padStart(8)} ${(after - before).toFixed(1).padStart(6)} ${Math.max(-99, low[1]).toFixed(1).padStart(7)} (${(low[0] - T >= 0 ? '+' : '') + (low[0] - T).toFixed(1)})  ${quiet.toFixed(1).padStart(6)} s`);
  });
}
