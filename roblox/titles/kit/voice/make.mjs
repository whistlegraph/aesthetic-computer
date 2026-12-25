#!/usr/bin/env node
// 🗣️ The spoken numbers and signs of the math titles, in @jeffrey's voice, aesthetivoxed.
//
//   node make.mjs                  build from the takes that are here (free), and say what is missing
//   node make.mjs --ask signs --budget N    ask ElevenLabs for the signs and calls (up to N characters)
//   node make.mjs --ask numbers --budget N  the same for every number, 0 to 168, said afresh
//   node make.mjs --check [7,plus]  whisper reads the words back, or only these, and some whole sums
//   node make.mjs --test           every number the games can ask, said from the table
//   node make.mjs --sum '12×7=84'  render one line as the game would join it, to build/sum.wav
//
// words.json → takes (Menu Band's 0…128, and takes/) → rax/voice/avox.py, one level
// note a word → voice.ogg, one sprite → Voice.luau and voice.json: { start, length } a word.
import { execFileSync, spawnSync } from 'node:child_process';
import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { homedir } from 'node:os';
import { join, resolve } from 'node:path';
import { hash } from '../../../../rax/voice/cache.mjs';
import { numberWords } from '../../../../rax/trick-calls.mjs';

const here = import.meta.dirname, root = resolve(here, '../../../..');
const build = join(here, 'build'), takes = join(here, 'takes');
const numbers = join(root, 'slab/menuband/Sources/MenuBand/Resources/voice-numbers');
const vault = process.env.AC_VAULT || join(root, 'aesthetic-computer-vault');
const python = process.env.PYTHON || join(root, 'pop/.venv/bin/python');
const FFMPEG = existsSync('/opt/homebrew/bin/ffmpeg') ? '/opt/homebrew/bin/ffmpeg' : 'ffmpeg';
const FS = 44100, GAP = 0.15;
const args = process.argv.slice(2), flag = name => args.includes(`--${name}`), value = name => args[args.indexOf(`--${name}`) + 1];
const ffmpeg = (...a) => execFileSync(FFMPEG, ['-loglevel', 'error', '-y', ...a]);
const env = { ...process.env, OPENBLAS_NUM_THREADS: '1', OMP_NUM_THREADS: '1' };

const { sound, heard, most, ask } = JSON.parse(readFileSync(join(here, 'words.json'), 'utf8'));
mkdirSync(build, { recursive: true });

// Where a word's take is: asked for by this file, else rax's 1 to 10 or Menu Band's
// 0 to 128, but only the ones whisper heard right (`heard`). It took "six" for "sex".
const rax = JSON.parse(readFileSync(join(root, 'rax/voice/manifest.json'), 'utf8')).clips;
function find(key) {
  const own = join(takes, `${key}.mp3`), menu = join(numbers, `${key}.mp3`);
  if (existsSync(own)) return own;
  if (!heard.includes(+key)) return null;
  if (/^([1-9]|10)$/.test(key)) return join(root, 'rax/voice', rax[key].file);
  return existsSync(menu) ? menu : null;
}
const words = [
  ...Array.from({ length: most + 1 }, (_, n) => ({ key: `${n}`, say: numberWords(n), text: `${numberWords(n)}.`, note: sound.number, group: 'numbers' })),
  ...Object.entries(ask).map(([key, w]) => ({ key, ...w, note: w.call ? sound.call : /hundred|thousand/.test(key) ? sound.number : sound.sign, group: 'signs' })),
].map(w => ({ ...w, take: find(w.key) }));
const missing = group => words.filter(w => w.group === group && !existsSync(join(takes, `${w.key}.mp3`)));
const cost = group => missing(group).reduce((n, w) => n + w.text.length, 0);

async function request(group) {
  const budget = Number(value('budget')), sum = cost(group);
  if (!['signs', 'numbers'].includes(group)) throw new Error('--ask signs or --ask numbers');
  if (!(flag('budget') && sum <= budget)) throw new Error(`This asks for ${sum} characters. Say --budget ${sum} to allow it.`);
  const { elevenLabsKey } = await import(join(root, 'pop/bin/elevenlabs-key.mjs'));
  const voice = JSON.parse(readFileSync(join(vault, 'voice/jeffrey-phonemes/library.json'), 'utf8'));
  mkdirSync(takes, { recursive: true });
  for (const { key, text } of missing(group)) {
    const res = await fetch(`https://api.elevenlabs.io/v1/text-to-speech/${voice.voice_id}/with-timestamps?output_format=mp3_44100_128`, {
      method: 'POST', headers: { 'xi-api-key': elevenLabsKey('ac'), 'content-type': 'application/json' },
      body: JSON.stringify({ text, model_id: voice.model, voice_settings: voice.voice_settings }),
    });
    if (!res.ok) throw new Error(`${key}: ElevenLabs said ${res.status}: ${(await res.text()).slice(0, 200)}`);
    const made = await res.json();
    writeFileSync(join(takes, `${key}.json`), JSON.stringify({ text, ...made.alignment }) + '\n');
    writeFileSync(join(takes, `${key}.mp3`), Buffer.from(made.audio_base64, 'base64'));
    words.find(w => w.key === key).take = join(takes, `${key}.mp3`);
    console.log(`  asked ${key} (${text.length})`);
  }
}

// One wav a word, made again only when its take or its sound changed.
function voices(list) {
  const seconds = f => Number(execFileSync('ffprobe', ['-v', 'error', '-show_entries', 'format=duration', '-of', 'csv=p=0', f]));
  const jobs = list.map(w => {
    const timed = w.take.startsWith(takes) ? w.take.replace(/\.mp3$/, '.json') : '', known = existsSync(timed);
    const id = `${w.key}-${hash({ take: readFileSync(w.take).toString('base64'), note: w.note, sound, v: 1 })}`;
    // Menu Band kept no letter times: the whole file is the word.
    const say = known ? w.say : 'x';
    const alignment = known ? timed : join(build, `${id}.json`);
    // bpm 6000: avox's grid shrinks to nothing, and a word keeps its own length.
    return { ...sound.avox, id, raw: w.take, alignment, known, say, notes: say.split(' ').map(() => w.note), bpm: 6000, register: 'written',
      wav: join(build, `${id}.wav`), mp3: join(build, `${id}.mp3`) };
  });
  const todo = jobs.filter(j => !existsSync(j.wav));
  for (const j of todo) if (!j.known) writeFileSync(j.alignment, JSON.stringify({ characters: ['x'], character_start_times_seconds: [0], character_end_times_seconds: [seconds(j.raw)] }));
  if (todo.length) {
    const batch = join(build, 'batch.json');
    writeFileSync(batch, JSON.stringify(todo));
    const run = spawnSync('nice', [python, '-W', 'ignore', join(root, 'rax/voice/avox.py'), batch], { encoding: 'utf8', maxBuffer: 1 << 26, env, stdio: ['ignore', 'pipe', 'ignore'] });
    if (run.status !== 0) throw new Error('avox.py failed');
    const made = JSON.parse(run.stdout), wrong = made.filter(m => m.error);
    if (wrong.length) throw new Error(wrong.map(m => `${m.id}: ${m.error}`).join('\n'));
    for (const m of made) writeFileSync(join(build, `${m.id}.measure.json`), JSON.stringify(m.measure));
  }
  return jobs;
}

const samples = file => {
  const raw = execFileSync(FFMPEG, ['-loglevel', 'error', '-i', file, '-f', 'f32le', '-ac', '1', '-ar', `${FS}`, '-'], { maxBuffer: 1 << 28 });
  return new Float32Array(raw.buffer.slice(raw.byteOffset, raw.byteOffset + raw.length));
};
const wav = (pcm, file) => {
  const raw = join(build, 'raw.f32');
  writeFileSync(raw, Buffer.from(pcm.buffer, pcm.byteOffset, pcm.byteLength));
  ffmpeg('-f', 'f32le', '-ar', `${FS}`, '-ac', '1', '-i', raw, '-c:a', 'pcm_s16le', file);
};
// Cut to what can be heard: `under` dB below the word's own peak, with the lows left
// out of the measure, for Menu Band's takes hum before and after the word.
function trim(x, under) {
  const bright = x.map((v, i) => Math.abs(v - 0.95 * (x[i - 1] || 0)));
  let peak = 0; for (const v of bright) peak = Math.max(peak, v);
  const over = peak * 10 ** (-under / 20);
  let a = 0, b = x.length - 1;
  while (bright[a] < over) a++;
  while (bright[b] < over) b--;
  const y = x.slice(Math.max(0, a - 0.008 * FS), Math.min(x.length, b + 0.02 * FS)), fade = 0.008 * FS;
  for (let i = 0; i < fade; i++) { y[i] *= i / fade; y[y.length - 1 - i] *= i / fade; }
  return y;
}

function sprite() {
  const ready = words.filter(w => w.take), jobs = voices(ready), clips = jobs.map(j => trim(samples(j.wav), j.known ? 46 : 30));
  const gap = Math.round(GAP * FS), all = new Float32Array(clips.reduce((n, c) => n + c.length + gap, gap)), table = {};
  let at = gap;
  clips.forEach((c, i) => {
    all.set(c, at);
    table[ready[i].key] = [Number((at / FS).toFixed(4)), Number((c.length / FS).toFixed(4))];
    at += c.length + gap;
  });
  wav(all, join(build, 'voice.wav'));
  // Ogg starts on its first sample; an mp3 has a decoder's delay in front.
  ffmpeg('-i', join(build, 'voice.wav'), '-c:a', sound.codec, '-strict', '-2', '-ac', '2', '-b:a', '128k', '-map_metadata', '-1', join(here, 'voice.ogg'));
  const seconds = Number((all.length / FS).toFixed(3));
  writeFileSync(join(here, 'voice.json'), JSON.stringify({ file: 'voice.ogg', seconds, words: table }, null, 1).replace(/\[\s+([\d.]+),\s+([\d.]+)\s+\]/g, '[$1, $2]') + '\n');
  writeFileSync(join(here, 'Voice.luau'), `-- Written by voice/make.mjs. Do not edit. Each word's { start, length } in voice.ogg, in seconds.\nreturn {\n${Object.entries(table).map(([k, v]) => `["${k}"]={${v}},`).join('\n')}\n}\n`);
  console.log(`voice.ogg: ${ready.length} words, ${seconds} s, ${(readFileSync(join(here, 'voice.ogg')).length / 1024).toFixed(0)} KB`);
}

// A line joined as the game joins it: Say.luau's own plan, cut from voice.ogg.
function joined(lines) {
  const out = execFileSync('luau', [join(here, 'tests/plan.luau'), '-a', ...lines], { encoding: 'utf8' }).trim().split('\n');
  const all = samples(join(here, 'voice.ogg'));
  return out.map((row, i) => {
    if (row.startsWith('missing')) throw new Error(`${lines[i]}: ${row}`);
    const cues = row.split(' ').map(c => c.split(',').map(Number));
    const last = cues.at(-1), x = new Float32Array(Math.ceil((last[0] + last[2]) * FS));
    for (const [when, from, length] of cues) {
      const a = Math.round(from * FS), o = Math.round(when * FS);
      for (let k = 0; k < length * FS && o + k < x.length; k++) x[o + k] += all[a + k];
    }
    return x;
  });
}

// Whisper hears each word three times over, in a window of its own: a word it has
// to guess at comes back wrong, and clear speech comes back right.
function check(only) {
  const model = join(homedir(), 'Models/ggml-large-v3-turbo-q5_0.bin'), all = samples(join(here, 'voice.ogg'));
  const { words: table } = JSON.parse(readFileSync(join(here, 'voice.json'), 'utf8')), out = join(build, 'heard');
  mkdirSync(out, { recursive: true });
  const said = new Map(Object.entries(table).map(([key, [from, length]]) => [key, all.slice(from * FS, (from + length) * FS)]));
  if (table.plus) for (const line of ['129', '142', '168', '12×7=84', '60+57=117', '132÷11=12', '√144=12', '9²=81', '47−19=28']) said.set(line, joined([line])[0]);
  const keys = [...said.keys()].filter(key => !only || only.includes(key));
  const files = keys.map((key, i) => {
    const x = said.get(key), gap = 0.4 * FS, three = new Float32Array(3 * (x.length + gap) + FS);
    for (let k = 0; k < 3; k++) three.set(x, Math.round(gap + k * (x.length + gap)));
    wav(three, join(build, 'check.wav'));
    ffmpeg('-i', join(build, 'check.wav'), '-ar', '16000', join(out, `${i}.wav`));
    return join(out, `${i}.wav`);
  });
  execFileSync('nice', ['whisper-cli', '-t', '2', '-mc', '0', '-ac', '768', '-m', model, '-l', 'en', '-np', '-nt', '-otxt', ...files], { stdio: 'ignore' });
  const plain = s => ` ${s.toLowerCase().replace(/[^a-z0-9]+/g, ' ').trim()} `;
  const wrong = [];
  keys.forEach((key, i) => {
    const text = readFileSync(`${files[i]}.txt`, 'utf8').trim().replace(/\s+/g, ' ');
    const word = words.find(w => w.key === key), number = /^\d+$/.test(key) ? numberWords(+key) : null;
    const spellings = [key, number, number?.replace('hundred ', 'hundred and '), word?.say].filter(Boolean).map(plain);
    // A joined sum is for a person to read: whisper writes them many ways.
    if (!word && !number) console.log(`  ${key} → ${text}`);
    else if (!spellings.some(s => plain(text).split(s.trimEnd()).length > 2)) wrong.push(`  ${key} → ${text}`);
  });
  console.log(`${wrong.length} of ${keys.length} not heard as asked\n${wrong.join('\n')}`);
}

if (flag('sum')) {
  wav(joined([value('sum')])[0], join(build, 'sum.wav'));
  console.log(join(build, 'sum.wav'));
} else if (flag('check')) check(value('check')?.split(','));
else if (flag('test')) console.log(execFileSync('luau', [join(here, 'tests/say.luau')], { encoding: 'utf8' }).trim());
else {
  if (flag('ask')) await request(value('ask'));
  for (const group of ['signs', 'numbers']) if (cost(group)) console.log(`${group}: ${missing(group).length} fresh takes would be ${cost(group)} characters (--ask ${group} --budget ${cost(group)})`);
  sprite();
}
