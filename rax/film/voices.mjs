#!/usr/bin/env node
// 🗣️ A film's spoken lines, made before the shoot so a take never waits on
// the network: each [handle, text, { scream }] in the film's `lines`, said in
// the voice the film gives that handle (`voices`: 'male:3', 'female:2' and so
// on, ElevenLabs's stock voices through aesthetic.computer/api/say, which
// keeps every take on AC's CDN). Each is kept as voices/<key>.mp3 with its
// length in voices/index.json; the director's line() plays them by that key.
// Each also keeps a mouth: how open the jaw is every 40 ms, 0 to 4, from the
// voice's loudness (the poses rax's episode-speech.mjs uses), so whoever says
// it is seen to say it. And each keeps its words' times, [start, end] seconds a
// word, as whisper.cpp hears them where it is installed (wordsOf), so a subtitle
// lights each word as it is said.
//
//   node rax/film/voices.mjs dive          fetch what is missing, list them all
import { createHash } from 'node:crypto';
import { existsSync, readFileSync, writeFileSync, mkdirSync, mkdtempSync, rmSync } from 'node:fs';
import { execFileSync } from 'node:child_process';
import { join, dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { homedir, tmpdir } from 'node:os';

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

// ⏱️ When each of a clip's words is said: [[start, end], …] in seconds, one a word of `text`, or null. whisper.cpp hears the clip, told the line
// first so it writes the line's own words ("gonna", not "going to"), and gives each token a time; a word starts at its first token. Its starts can
// fall in the silence before a word, so each moves on to where the mouth (mouthOf) next opens; a word ends where the mouth last closes before the
// next begins. Its times are rough on a quick clip: a word it puts after the voice has stopped is split off the one before it at that one's
// longest pause, or by letters when it has none. A line whisper hears with a different number of words gets null: the mouth alone times it.
const WHISPER = ['/opt/homebrew/bin/whisper-cli', '/usr/local/bin/whisper-cli'].find((f) => existsSync(f));
const WHISPER_MODEL = [process.env.WHISPER_MODEL, join(homedir(), 'Models/ggml-small.en.bin'), join(homedir(), '.cache/whisper-cpp/ggml-base.en.bin')].find((f) => f && existsSync(f));
export function wordsOf(file, text, mouth) {
  if (!WHISPER || !WHISPER_MODEL) return null;
  const dir = mkdtempSync(join(tmpdir(), 'rax-words-')), wav = join(dir, 'clip.wav');
  try {
    execFileSync(FFMPEG, ['-v', 'error', '-y', '-i', file, '-ar', '16000', '-ac', '1', wav]);
    execFileSync(WHISPER, ['-m', WHISPER_MODEL, '-f', wav, '-ojf', '-of', join(dir, 'clip'), '-np', '--prompt', text], { stdio: 'ignore' });
    const starts = [];
    for (const segment of JSON.parse(readFileSync(join(dir, 'clip.json'), 'utf8')).transcription)
      for (const token of segment.tokens || []) {
        if (/^\s*\[_|^<\|/.test(token.text) || !token.text.trim()) continue;
        if (/^\s/.test(token.text) || !starts.length) starts.push(token.offsets.from / 1000);
      }
    return timesOf(starts, text, mouth);
  } catch { return null; } finally { rmSync(dir, { recursive: true, force: true }); }
}

// The arithmetic of that, apart from whisper: each word's heard start, the line, its mouth → [[start, end], …] or null.
export function timesOf(starts, text, mouth) {
  const list = text.split(' ').filter(Boolean), open = [...(mouth || '')].map(Number), F = 0.04, ms = (t) => Math.round(t * 1000) / 1000;
  if (starts.length !== list.length) return null;
  const voiced = open.flatMap((v, i) => (v > 0 ? [i] : []));
  if (!voiced.length) return null;
  const first = voiced[0], last = voiced.at(-1);
  const opens = (i) => open[i] > 0, nextOpen = (i) => { while (i <= last && !opens(i)) i++; return i; };
  // (Each word's first frame: its heard start, moved on to the mouth; a word heard past the voice, or not after the one before, is marked lost.)
  const at = starts.map((s) => Math.round(s / F));
  const frames = [];
  // (A start heard in the weak tail of the word before, just ahead of a real pause, 0.12 s or more, is the next word's start after that pause:
  // "bro." trails off, a breath, then "that's". Not past the next word's own heard start.)
  const runEnd = (f) => { while (f + 1 <= last && opens(f + 1)) f++; return f; };
  at.forEach((f, i) => {
    let frame = i === 0 ? nextOpen(Math.max(first, Math.min(f, last))) : nextOpen(Math.max(f, first));
    if (i > 0 && frame <= last) {
      const end = runEnd(frame), after = nextOpen(end + 1), limit = i + 1 < at.length ? at[i + 1] : last + 1;
      if (open.slice(frame, end + 1).every((v) => v <= 2) && after - end - 1 >= 3 && after <= last && after < limit) frame = after;
    }
    frames.push(frame <= last && (i === 0 || frame > (frames.at(-1) ?? -1)) ? frame : null);
  });
  // (Lost words take the span of the last found word before them, split at its longest pauses, else by letters.)
  for (let i = 0; i < frames.length; i++) {
    if (frames[i] !== null) continue;
    let j = i; while (j < frames.length && frames[j] === null) j++;
    const from = frames[i - 1] ?? first, to = j < frames.length ? frames[j] : last + 1, lost = j - i;
    const gaps = [];
    for (let f = from + 1; f < to; f++) if (!opens(f) && opens(f - 1)) { let g = f; while (g < to && !opens(g)) g++; if (g < to) gaps.push([g - f, g]); }
    gaps.sort((a, b) => b[0] - a[0]);
    const cuts = gaps.slice(0, lost).map(([, g]) => g).sort((a, b) => a - b);
    const letters = list.slice(i - 1, j).map((w) => w.length), all = letters.reduce((a, b) => a + b, 0);
    for (let k = 0; k < lost; k++) {
      const share = letters.slice(0, k + 1).reduce((a, b) => a + b, 0) / all;
      frames[i + k] = cuts[k] ?? Math.max(from + 1 + k, Math.round(from + (to - from) * share));
    }
    i = j - 1;
  }
  return frames.map((f, i) => {
    let end = i + 1 < frames.length ? frames[i + 1] : last + 1;
    while (end - 1 > f && !opens(end - 1)) end--;
    return [ms(f * F), ms(Math.max(end, f + 1) * F)];
  });
}

export const voiceIndex = () => (existsSync(INDEX) ? JSON.parse(readFileSync(INDEX, 'utf8')) : {});

// What the director plays for `handle` saying `text`: { key, file, seconds }.
export function spoken(film, handle, text) {
  const entry = (film.lines || []).find(([who, words]) => who === handle && words === text);
  if (!entry) throw Error(`${film.name} has no line for @${handle}: "${text}" (add it to the film's lines)`);
  const voice = film.voices?.[handle];
  if (!voice) throw Error(`${film.name} gives @${handle} no voice`);
  const key = lineKey(voice, text, entry[2]), clip = voiceIndex()[key];
  if (!clip || !existsSync(join(VOICES, `${key}.mp3`))) throw Error(`@${handle}'s "${text}" is not made yet: node rax/film/voices.mjs ${film.name.split('-')[0]}`);
  return { key, file: join(VOICES, `${key}.mp3`), seconds: clip.seconds, mouth: clip.mouth || '', words: clip.words || null };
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
    const mouth = mouthOf(file), words = wordsOf(file, text, mouth) ?? index[key]?.words ?? null; // (a machine without whisper keeps the times it was given)
    index[key] = { voice, text, scream: !!opts.scream, seconds: Math.round(seconds * 1000) / 1000, mouth, ...(words ? { words } : {}) };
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
