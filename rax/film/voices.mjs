#!/usr/bin/env node
// 🗣️ A film's spoken lines, made before the shoot so a take never waits on
// the network: each [handle, text, { scream }] in the film's `lines`, said in
// the voice the film gives that handle (`voices`: 'male:3', 'female:2' and so
// on, ElevenLabs's stock voices through aesthetic.computer/api/say, which
// keeps every take on AC's CDN). Each is kept as voices/<key>.mp3 with its
// length in voices/index.json; the director's line() plays them by that key.
// Each also keeps a mouth: how open the jaw is every 40 ms, 0 to 4, from the
// voice's loudness (the poses rax's episode-speech.mjs uses), so whoever says
// it is seen to say it.
//
//   node rax/film/voices.mjs dive          fetch what is missing, list them all
import { createHash } from 'node:crypto';
import { existsSync, readFileSync, writeFileSync, mkdirSync } from 'node:fs';
import { execFileSync } from 'node:child_process';
import { join, dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { homedir } from 'node:os';

const here = dirname(fileURLToPath(import.meta.url));
export const VOICES = join(here, 'voices');
const INDEX = join(VOICES, 'index.json');
const SAY = 'https://aesthetic.computer/api/say';
const FFPROBE = existsSync('/opt/homebrew/bin/ffprobe') ? '/opt/homebrew/bin/ffprobe' : 'ffprobe';
const FFMPEG = existsSync('/opt/homebrew/bin/ffmpeg') ? '/opt/homebrew/bin/ffmpeg' : 'ffmpeg';

// 👄 A clip's jaw, every 40 ms: its loudness there against its loud parts, as 0 (shut) to 4 (wide).
export function mouthOf(file) {
  const raw = execFileSync(FFMPEG, ['-v', 'error', '-i', file, '-ac', '1', '-ar', '8000', '-f', 'f32le', 'pipe:1'], { maxBuffer: 1 << 26 });
  const x = new Float32Array(raw.buffer, raw.byteOffset, raw.byteLength / 4), step = 320, levels = [];
  for (let i = 0; i < x.length; i += step) {
    let sum = 0, n = 0;
    for (let j = i; j < Math.min(x.length, i + step); j++, n++) sum += x[j] * x[j];
    levels.push(Math.sqrt(sum / Math.max(1, n)));
  }
  const loud = [...levels].sort((a, b) => a - b)[Math.floor(levels.length * 0.9)] || 1e-6;
  return levels.map((l) => { const v = l / loud; return v < 0.1 ? 0 : v < 0.25 ? 1 : v < 0.45 ? 2 : v < 0.7 ? 3 : 4; }).join('').replace(/0+$/, '0');
}

// One line's key: the voice, the words and how they are said.
export const lineKey = (voice, text, { scream = false } = {}) =>
  createHash('sha1').update(JSON.stringify([voice, text, !!scream])).digest('hex').slice(0, 12);

export const voiceIndex = () => (existsSync(INDEX) ? JSON.parse(readFileSync(INDEX, 'utf8')) : {});

// What the director plays for `handle` saying `text`: { key, file, seconds }.
export function spoken(film, handle, text) {
  const entry = (film.lines || []).find(([who, words]) => who === handle && words === text);
  if (!entry) throw Error(`${film.name} has no line for @${handle}: "${text}" (add it to the film's lines)`);
  const voice = film.voices?.[handle];
  if (!voice) throw Error(`${film.name} gives @${handle} no voice`);
  const key = lineKey(voice, text, entry[2]), clip = voiceIndex()[key];
  if (!clip || !existsSync(join(VOICES, `${key}.mp3`))) throw Error(`@${handle}'s "${text}" is not made yet: node rax/film/voices.mjs ${film.name.split('-')[0]}`);
  return { key, file: join(VOICES, `${key}.mp3`), seconds: clip.seconds, mouth: clip.mouth || '' };
}

// 🎙️ A voice is a stock one ('male:3', 'female:2': ElevenLabs's, through say) or a person's own consented clone by name:
// 'jeffrey' (his Professional Voice Clone, say's default) or 'prutti' (Pruttivox, his Instant Voice Clone: say lets any signed-in
// handle ask for it, logs who asked with every clip, and Prutti hears them and can veto any; marketing/klokkentales/SCORE.md).
// A film made public with a clone in it says that its voices are synthetic.
export const CLONES = new Set(['jeffrey', 'prutti']);
export const sayVoice = (voice) => (CLONES.has(voice) ? { provider: voice } : { provider: 'eleven', voice });
function sayAuth(voice) {
  if (voice !== 'prutti') return {};
  const file = process.env.AC_TOKEN_FILE || join(homedir(), '.ac-token');
  const token = existsSync(file) ? JSON.parse(readFileSync(file, 'utf8')).access_token : null;
  if (!token) throw Error('Pruttivox needs a signed-in handle: node tezos/ac-login.mjs login');
  return { Authorization: `Bearer ${token}` };
}

export async function makeVoices(film, log = console.log) {
  mkdirSync(VOICES, { recursive: true });
  const index = voiceIndex();
  for (const [who, text, opts = {}] of film.lines || []) {
    const voice = film.voices?.[who];
    if (!voice) throw Error(`${film.name} gives @${who} no voice`);
    const key = lineKey(voice, text, opts), file = join(VOICES, `${key}.mp3`);
    if (!existsSync(file)) {
      const r = await fetch(SAY, { method: 'POST', headers: { 'Content-Type': 'application/json', ...sayAuth(voice) },
        body: JSON.stringify({ from: text, ...sayVoice(voice), scream: !!opts.scream }) });
      if (!r.ok) throw Error(`say refused "${text}": ${r.status} ${await r.text()}`);
      writeFileSync(file, Buffer.from(await r.arrayBuffer()));
    }
    const seconds = Number(execFileSync(FFPROBE, ['-v', 'error', '-show_entries', 'format=duration', '-of', 'csv=p=0', file]).toString().trim());
    index[key] = { voice, text, scream: !!opts.scream, seconds: Math.round(seconds * 1000) / 1000, mouth: mouthOf(file) };
    log(`  ${key}  @${who.padEnd(6)} ${voice.padEnd(9)} ${seconds.toFixed(2)} s  ${text}`);
  }
  writeFileSync(INDEX, JSON.stringify(index, null, 1) + '\n');
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const name = process.argv[2];
  if (!name) { console.error('usage: voices.mjs <film>'); process.exit(2); }
  const film = (await import(`./films/${name}.mjs`)).default;
  await makeVoices(film);
}
