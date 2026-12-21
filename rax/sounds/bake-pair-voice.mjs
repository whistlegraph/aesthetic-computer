// Run node rax/sounds/bake-pair-voice.mjs with eSpeak NG and FFmpeg.
import { execFileSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { PAIR_ALPHABET, PAIR_SLOT } from '../pair-voice.mjs';

const rate = 24000, stride = rate * PAIR_SLOT;
const bank = new Float32Array(stride * PAIR_ALPHABET.length);
for (const [i, ch] of [...PAIR_ALPHABET].entries()) {
  const wav = execFileSync('espeak-ng', ['--stdout', '-z', '-v', 'en-us+f3', '-p', '50', '-s', '158', '-a', '110', ch]);
  const raw = execFileSync('ffmpeg', ['-loglevel', 'error', '-i', 'pipe:0', '-ar', String(rate), '-af',
    'highpass=f=120,lowpass=f=6500', '-f', 'f32le', 'pipe:1'], { input: wav });
  const samples = new Float32Array(raw.buffer, raw.byteOffset, raw.length / 4);
  const voiced = x => Math.abs(x) > .004;
  const start = Math.max(0, samples.findIndex(voiced) - 180);
  const end = Math.min(samples.length, samples.findLastIndex(voiced) + 420);
  const n = end - start, lead = 360;
  if (n < .12 * rate || lead + n > stride - .1 * rate) throw Error('Check the length of ' + ch);
  // Even out the syllables and leave some silence on both sides of each cut.
  let energy = 0;
  for (let j = start; j < end; j++) energy += samples[j] ** 2;
  const gain = .16 / Math.sqrt(energy / n);
  for (let j = 0; j < n; j++) {
    const fade = Math.min(1, j / 72, (n - j) / 192);
    bank[i * stride + lead + j] = .85 * fade * Math.tanh(samples[start + j] * gain);
  }
}
execFileSync('ffmpeg', ['-loglevel', 'error', '-f', 'f32le', '-ar', String(rate), '-ac', '1', '-i', 'pipe:0',
  '-c:a', 'libmp3lame', '-q:a', '5', '-map_metadata', '-1', '-bitexact', '-y',
  fileURLToPath(new URL('pair-voice.mp3', import.meta.url))], { input: Buffer.from(bank.buffer) });
