#!/usr/bin/env node
// 🦋 The butterfly's syllables, sung by @jeffrey: rax's own bank (rax/sounds/imab-pop.mp3, one
// second a stone, on the tune), cut to its words → build/song.ogg and src/shared/Song.luau.
//
//   node song.mjs [asset id]      the id stays as it is unless one is given
import { execFileSync } from 'node:child_process';
import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { attackDelay, obbyScore, voiceMillis } from '../../../rax/stone-glyphs.mjs';

const here = import.meta.dirname, FS = 44100, GAP = 0.15, out = join(here, 'src/shared/Song.luau');
const bank = execFileSync('ffmpeg', ['-v', 'error', '-i', join(here, '../../../rax/sounds', obbyScore().bank), '-f', 'f32le', '-ac', '1', '-ar', `${FS}`, '-'], { maxBuffer: 1 << 28 });
const x = new Float32Array(bank.buffer.slice(bank.byteOffset, bank.byteOffset + bank.length)), count = obbyScore().marks.length;
if (Math.abs(x.length / FS - count) > 0.2) throw new Error(`The bank is ${x.length / FS} s for ${count} syllables.`);
const cuts = [], words = [];
let at = GAP;
for (let i = 0; i < count; i++) {
  // What follows a word in its second is rax's harmony, not the word.
  const long = attackDelay + voiceMillis(i) / 1000, y = x.slice(i * FS, Math.round((i + long) * FS)), fade = Math.round(0.012 * FS);
  for (let k = 0; k < fade; k++) y[y.length - 1 - k] *= k / fade;
  words.push([Math.round(at * FS), y]);
  cuts.push([Number(at.toFixed(4)), Number(long.toFixed(4))]);
  at += long + GAP;
}
const all = new Float32Array(Math.ceil(at * FS));
for (const [from, y] of words) all.set(y, from);
const peak = all.reduce((m, v) => Math.max(m, Math.abs(v)), 0);
mkdirSync(join(here, 'build'), { recursive: true });
execFileSync('ffmpeg', ['-v', 'error', '-y', '-f', 'f32le', '-ar', `${FS}`, '-ac', '1', '-i', '-', '-c:a', 'vorbis', '-strict', '-2', '-ac', '2', '-b:a', '128k', '-map_metadata', '-1', join(here, 'build/song.ogg')],
  { input: Buffer.from(all.map(v => v * 0.89 / peak).buffer) });
const id = process.argv[2] ?? (existsSync(out) && readFileSync(out, 'utf8').match(/id = (\d+)/)?.[1]) ?? 0;
writeFileSync(out, `-- Written by song.mjs. Do not edit. Each syllable's { start, length } in the recording, in seconds.\nreturn { id = ${id || 0}, cuts = {\n${cuts.map(c => `\t{ ${c.join(', ')} },`).join('\n')}\n} }\n`);
console.log(`${count} syllables, ${at.toFixed(1)} s, id ${id || 0}`);
