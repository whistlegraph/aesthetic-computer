// Rebuild with node rax/sounds/bake-tramp-alphabet.mjs (eSpeak NG + FFmpeg).
import { execFileSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { alphabetLines, LETTER_SLOT } from '../tramp-alphabet.mjs';
import { countKey, callMelody } from '../trick-calls.mjs';
import { voxArp } from '../vox-arp.mjs';

const rate = 24000, stride = rate * LETTER_SLOT;
const bank = new Float32Array(stride * alphabetLines.size);
for (const {kind, text, slot} of alphabetLines.values()) {
  const letter = kind === 'count';
  const wav = execFileSync('espeak-ng', ['--stdout','-z','-v','en-us+f3','-s','164','-p',letter?'54':'45', text]);
  const raw = execFileSync('ffmpeg', ['-loglevel','error','-i','pipe:0','-ar',String(rate),'-af',
    'highpass=f=120,lowpass=f=7600','-f','f32le','pipe:1'], {input:wav});
  const audio = new Float32Array(raw.buffer,raw.byteOffset,raw.length/4);
  const voiced = x => Math.abs(x) > .004;
  const start = Math.max(0,audio.findIndex(voiced)-180);
  const samples = audio.subarray(start,audio.findLastIndex(voiced)+420);
  const n = samples.length;
  if (n<.1*rate || n>stride-.05*rate) throw Error('Check duration of '+text+' ('+n/rate+'s)');
  // The letter takes the note of the corresponding number. Keep speech
  // clear of the harmony so the consonants in the examples stay distinct.
  if (letter) voxArp(samples,rate,callMelody(countKey(slot/3+1))[0],.45);
  const gain = .15 / Math.sqrt(samples.reduce((sum,x)=>sum+x*x,0)/n);
  for (let j=0;j<n;j++) {
    const fade = Math.min(1,j/72,(n-j)/192);
    bank[slot*stride+360+j] = .88 * fade * Math.tanh(samples[j]*gain);
  }
}
execFileSync('ffmpeg', ['-loglevel','error','-f','f32le','-ar',String(rate),'-ac','1','-i','pipe:0',
  '-c:a','libmp3lame','-q:a','5','-map_metadata','-1','-bitexact','-y',
  fileURLToPath(new URL('tramp-alphabet.mp3',import.meta.url))], {input:Buffer.from(bank.buffer)});
