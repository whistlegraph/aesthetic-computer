// Whistlegraph medium: a drawing you sing, made as a .whistlegraph file.
//
// The artifact keeps score.whistlegraph (the file itself, media/whistlegraph/
// format.mjs) and renders it on every change: film.mp4, the performance with
// its voice under it, and page.png, the finished drawing. outline.json is
// what the agent reads instead of thousands of points: the marks by name, the
// voices and their syllables, and the checker's advice. The same file plays
// in Aesel's whistlegraph core (/play, ac_core), where the renderer, voice
// and take can be swapped while it runs.
import { readFile, writeFile, mkdir, lstat, rename, unlink, stat } from 'node:fs/promises';
import { join, extname } from 'node:path';
import { randomUUID } from 'node:crypto';
import { readWhistlegraph, writeWhistlegraph, checkWhistlegraph, turnsOf, turnStep, voiceIndex, MIME } from '../../media/whistlegraph/format.mjs';
import { rendererIds, DEFAULT_RENDERER } from '../../media/whistlegraph/render.mjs';
import { renderFilm, renderPage } from '../../media/whistlegraph/film.mjs';

export const kind = 'whistlegraph';
const SOURCE = 'score.whistlegraph';
const OUTPUTS = [SOURCE, 'outline.json', 'page.png', 'film.mp4'];
const AUDIO = { '.mp3': 'audio/mpeg', '.m4a': 'audio/mp4', '.wav': 'audio/wav', '.ogg': 'audio/ogg', '.flac': 'audio/flac', '.aac': 'audio/aac' };
const MAX_AUDIO = 8 * 1024 * 1024;

async function prepare(root) {
  await mkdir(root, { recursive: true });
  for (const file of OUTPUTS) {
    try { const info = await lstat(join(root, file)); if (!info.isFile() || info.isSymbolicLink()) throw new Error(`Unsafe artifact path: ${file}`); }
    catch (error) { if (error.code !== 'ENOENT') throw error; }
  }
}
async function atomic(root, file, bytes) {
  const tmp = join(root, `.${file}.${randomUUID()}.tmp`);
  try { await writeFile(tmp, bytes, { flag: 'wx' }); await rename(tmp, join(root, file)); }
  finally { await unlink(tmp).catch(() => {}); }
}
async function load(root) { await prepare(root); return readWhistlegraph(await readFile(join(root, SOURCE))); }

// What the agent reads: everything but the points.
function outline(wg, check, render) {
  return {
    manifest: wg.manifest,
    marks: wg.marks.map((mark, i) => ({ mark: i, name: mark.name, note: mark.note, notes: mark.notes, points: mark.points.length, alts: mark.alts.length, turns: turnsOf(mark.points, turnStep(wg)).map(({ at, degrees, rise }) => ({ at, degrees, rise })) })),
    voices: wg.voices.map((voice) => ({ id: voice.id, lang: voice.lang, singer: voice.singer, audio: voice.audio, start: voice.start, syllables: voice.syllables })),
    files: Object.fromEntries(Object.entries(wg.files).map(([name, file]) => [name, { type: file.type, bytes: Math.floor(file.base64.length * 0.75) }])),
    check: check.notes,
    rendered: render,
    renderers: rendererIds(),
  };
}

// Write the file and everything rendered from it, in one revision.
async function save(root, wg, { renderer, voice, take } = {}) {
  wg = readWhistlegraph(wg);
  await prepare(root);
  const look = renderer || wg.manifest.renderer || DEFAULT_RENDERER;
  const v = voiceIndex(wg, voice);
  const check = checkWhistlegraph(wg);
  await atomic(root, SOURCE, writeWhistlegraph(wg));
  const tmp = join(root, `.film.${randomUUID()}.mp4`);
  let film;
  try { film = await renderFilm(wg, tmp, { renderer: look, voice: v, take: take | 0 }); await rename(tmp, join(root, 'film.mp4')); }
  finally { await unlink(tmp).catch(() => {}); }
  await atomic(root, 'page.png', renderPage(wg, { renderer: 'paper', voice: v, take: take | 0 }));
  await atomic(root, 'outline.json', `${JSON.stringify(outline(wg, check, film), null, 1)}\n`);
  const sung = wg.voices[v];
  return {
    files: OUTPUTS,
    preview: { path: 'film.mp4', mime: 'video/mp4' },
    summary: `${wg.manifest.title} · ${wg.marks.length} marks · ${sung.id} (${sung.lang}) · ${film.seconds}s in ${look}${film.take ? ` · take ${film.take}` : ''}${film.audio ? '' : ' · silent'}${check.notes.length ? ` · ${check.notes.length} to check` : ''}`,
    metadata: { mime: MIME, check: check.notes, film },
  };
}

// A first score of our own: a cloud, sung "float-ing by and rain", no audio.
// Its three puffs end where the next begins, and each turns smoothly.
function starter(name) {
  const arc = (cx, cy, r, a0, a1, n = 24) => Array.from({ length: n + 1 }, (_, i) => { const a = (a0 + ((a1 - a0) * i) / n) * Math.PI / 180; return [+(cx + r * Math.cos(a)).toFixed(1), +(cy + r * Math.sin(a)).toFixed(1)]; });
  const marks = [
    { name: 'left puff', points: arc(30, 62, 18, 90, 285) },
    { name: 'top puff', points: arc(60, 42, 25.5, 174, 366) },
    { name: 'right puff', points: arc(90, 62, 18, 255, 450) },
    { name: 'underside', points: [[90, 80], [30, 80]] },
    { name: 'rain', points: [[54, 90], [52, 104]] },
  ];
  const words = ['float', 'ing', 'by', 'and', 'rain'];
  const syllables = words.map((text, i) => ({ text, mark: i, from: +(0.4 + i * 0.7).toFixed(2), to: +(0.4 + i * 0.7 + 0.62).toFixed(2) }));
  return { format: 'ac.whistlegraph', version: 1, manifest: { title: name || 'cloud', renderer: 'sky' }, marks, voices: [{ id: 'voice', lang: 'en', syllables }] };
}

const path = { type: 'array', minItems: 2, maxItems: 4096, items: { type: 'array', items: { type: 'number' }, minItems: 2, maxItems: 2 } };
const syllable = { type: 'object', properties: { text: { type: 'string' }, mark: { type: ['integer', 'null'] }, from: { type: 'number' }, to: { type: 'number' } }, required: ['text', 'mark', 'from', 'to'], additionalProperties: false };
const voice = { type: 'object', properties: { id: { type: 'string' }, lang: { type: 'string' }, singer: { type: 'string' }, audio: { type: 'string' }, start: { type: 'number' }, syllables: { type: 'array', items: syllable } }, required: ['id', 'lang', 'syllables'] };
const choice = { renderer: { type: 'string', enum: rendererIds() }, voice: { type: 'string', description: 'A voice id or language; the first voice otherwise.' }, take: { type: 'integer', minimum: 0, description: '0 is the drawing as written; any other number draws each mark from among its alternates, the same way every time.' } };

export const actions = [
  { name: 'set_score', description: 'Write the whole whistlegraph: marks (the drawing: each a path of [x, y] points in any units, with an optional name, MIDI note or notes, and alternate paths) and voices (each a singer in one language whose syllables name the mark they draw, or null for a pickup, in seconds from the voice\'s start). Every voice sings every mark. The whistlegraph rule: a turn of 30° or more inside a mark starts a new gesture, a shift to the mark\'s next syllable when one mark is sung on several syllables, or a bend in the syllable it is sung on. So draw a turn where the singing moves and a smooth curve where a note holds; notes lists each gesture\'s MIDI note in order (without it a turn steps along the major pentatonic, C D E G A, up when the pen heads up the page, down when it heads down). Omit files to keep the audio already embedded. Renders film.mp4 and page.png.', inputSchema: { type: 'object', properties: { whistlegraph: { type: 'object', properties: { manifest: { type: 'object' }, marks: { type: 'array', items: { type: 'object', properties: { name: { type: 'string' }, note: { type: 'integer' }, notes: { type: 'array', items: { type: 'integer', minimum: 0, maximum: 127 } }, points: path, alts: { type: 'array', items: path } }, required: ['points'] } }, voices: { type: 'array', items: voice } }, required: ['marks', 'voices'] }, ...choice }, required: ['whistlegraph'], additionalProperties: false } },
  { name: 'set_mark', description: 'Replace one mark\'s path, name, note, notes (one a gesture) or alternates by index, or add a mark at the end (index = the number of marks); a new mark must then be sung, so follow with set_voice. Renders again.', inputSchema: { type: 'object', properties: { index: { type: 'integer', minimum: 0 }, name: { type: 'string' }, note: { type: 'integer', minimum: 0, maximum: 127 }, notes: { type: 'array', items: { type: 'integer', minimum: 0, maximum: 127 } }, points: path, alts: { type: 'array', items: path } }, required: ['index'], additionalProperties: false } },
  { name: 'set_voice', description: 'Add a voice, or replace the voice with the same id: another language or singer for the same drawing, with its own syllable timing. Renders in that voice.', inputSchema: { type: 'object', properties: { voice, renderer: choice.renderer, take: choice.take }, required: ['voice'], additionalProperties: false } },
  { name: 'set_audio', description: 'Give a voice its sound: a local audio file (mp3, m4a, wav, ogg, flac; 8 MB at most) embedded in the whistlegraph, or an https address. start is the second in that audio where the voice\'s clock begins. Renders again with the sound.', inputSchema: { type: 'object', properties: { voice: { type: 'string' }, path: { type: 'string' }, url: { type: 'string' }, start: { type: 'number', minimum: 0 } }, additionalProperties: false } },
  { name: 'render', description: `Render film.mp4 and page.png again with another renderer (${rendererIds().join(', ')}), voice or take. The file does not change.`, inputSchema: { type: 'object', properties: choice, additionalProperties: false } },
  { name: 'check', description: 'Check the score without changing it. Turns of 30° or more are gestures, listed per mark in outline.json, not faults. Advice only where drawing and singing disagree: a mark sung on more syllables than its turns can part, notes that do not match the gestures, syllables that run into each other.', inputSchema: { type: 'object', properties: {}, additionalProperties: false } },
];

export async function create({ root, name }) { return save(root, starter(name)); }

export async function run({ root, action, input = {} }) {
  if (action === 'set_score') {
    const previous = await load(root).catch(() => null);
    const wg = { format: 'ac.whistlegraph', version: 1, ...input.whistlegraph };
    if (wg.files === undefined && previous) wg.files = previous.files;
    return save(root, wg, input);
  }
  const wg = await load(root);
  if (action === 'set_mark') {
    const i = input.index;
    if (!Number.isInteger(i) || i < 0 || i > wg.marks.length) throw new Error(`index must be 0–${wg.marks.length}.`);
    const mark = { ...(wg.marks[i] || {}) };
    for (const key of ['name', 'note', 'notes', 'points', 'alts']) if (input[key] !== undefined) mark[key] = input[key];
    if (!mark.points) throw new Error('A new mark needs points.');
    wg.marks[i] = mark;
    return save(root, wg);
  }
  if (action === 'set_voice') {
    const at = wg.voices.findIndex((v) => v.id === input.voice?.id);
    if (at < 0) wg.voices.push(input.voice); else wg.voices[at] = { ...wg.voices[at], ...input.voice };
    return save(root, wg, { voice: input.voice?.id, renderer: input.renderer, take: input.take });
  }
  if (action === 'set_audio') {
    const v = voiceIndex(wg, input.voice), sung = wg.voices[v];
    if (input.url) {
      if (!/^https:\/\//.test(input.url)) throw new Error('url must be an https address.');
      sung.audio = input.url;
    } else if (input.path) {
      const type = AUDIO[extname(input.path).toLowerCase()];
      if (!type) throw new Error(`Audio must be one of ${Object.keys(AUDIO).join(' ')}.`);
      const info = await stat(input.path);
      if (!info.isFile() || info.size === 0 || info.size > MAX_AUDIO) throw new Error('Audio must be a file of at most 8 MB.');
      const name = `${sung.id}${extname(input.path).toLowerCase()}`.replace(/[^\w.-]/g, '-');
      wg.files = { ...wg.files, [name]: { type, base64: (await readFile(input.path)).toString('base64') } };
      sung.audio = name;
    } else throw new Error('Give a path or a url.');
    if (input.start !== undefined) sung.start = input.start;
    return save(root, wg, { voice: v });
  }
  if (action === 'render') return save(root, wg, input);
  if (action === 'check') {
    // Advice only: the film and page from the last render stay as they are.
    const check = checkWhistlegraph(wg), last = JSON.parse(await readFile(join(root, 'outline.json'), 'utf8'));
    await atomic(root, 'outline.json', `${JSON.stringify(outline(wg, check, last.rendered), null, 1)}\n`);
    return { files: OUTPUTS, preview: { path: 'film.mp4', mime: 'video/mp4' }, summary: check.notes.length ? `${check.notes.length} to check` : 'Nothing to check', metadata: { mime: MIME, check: check.notes, film: last.rendered } };
  }
  throw new Error(`Unknown whistlegraph action: ${action}`);
}
