// 🗣️ The pure half of rax's voice generator (generate.mjs): what a line becomes
// before any request is made. What is sent, what it costs, and the two hashes
// the cache stands on:
//
//   takeHash  the request (text sent, voice, model, settings, seed)
//             → out/raw/<takeHash>.mp3 + .json. Same hash, no request.
//   clipHash  the take plus how it is processed (notes, beats, stress, level…)
//             → clips/<id>-<clipHash 8>.mp3. Same hash and the file there: kept.
//
// So changing a note or a length re-processes a take already paid for, and only
// a change to the words, the mood, the voice or the take number asks again.
import { createHash } from 'node:crypto';

// (Bump when avox.py changes what a clip sounds like: every clip is made again from its raw take, at no cost.)
export const PROC_VERSION = 6;

// 🎭 Deliveries, as eleven_v4 audio tags: [what goes before the words, what ends them].
export const MOODS = {
  plain: ['', '.'],
  calm: ['[calm] ', '.'],
  excited: ['[excited] ', '!'],
  shout: ['[shouting] ', '!'],
  urgent: ['[urgently] ', '!'],
  whisper: ['[whispers] ', '.'],
  deadpan: ['[deadpan] ', '.'],
};

const NOTE = { c: 0, d: 2, e: 4, f: 5, g: 7, a: 9, b: 11 };
// "G2" → Hz (A4 = 440). `#` and `b` are read.
export function noteHz(name) {
  const m = /^([a-g])([#b]?)(-?\d)$/i.exec(String(name).trim());
  if (!m) throw new Error(`not a note: ${name}`);
  const midi = 12 * (Number(m[3]) + 1) + NOTE[m[1].toLowerCase()] + (m[2] === '#' ? 1 : m[2] === 'b' ? -1 : 0);
  return 440 * 2 ** ((midi - 69) / 12);
}

// The pitch classes of a key's major pentatonic, which is all the tower plays (sfx.mjs SCALE).
export function inKey(name, key = 'G') {
  const pc = (n) => ((Math.round(12 * Math.log2(noteHz(n) / 440)) % 12) + 12 + 9) % 12;
  const root = pc(`${key}4`);
  return [0, 2, 4, 7, 9].includes((pc(name) - root + 12) % 12);
}

const stable = (v) => Array.isArray(v) ? `[${v.map(stable).join(',')}]`
  : v && typeof v === 'object' ? `{${Object.keys(v).sort().map((k) => `${JSON.stringify(k)}:${stable(v[k])}`).join(',')}}`
  : JSON.stringify(v ?? null);
export const hash = (v) => createHash('sha256').update(stable(v)).digest('hex').slice(0, 16);

// A line of lines.json with the file's defaults under it.
export function resolveLine(line, defaults = {}) {
  if (!/^[a-z0-9][a-z0-9-]*$/.test(line.id || '')) throw new Error(`bad id: ${JSON.stringify(line.id)} (a-z, 0-9 and - only)`);
  if (!line.text) throw new Error(`${line.id}: no text`);
  const say = line.say || line.text;
  const words = say.trim().split(/\s+/);
  const mood = line.mood || defaults.mood || 'plain';
  if (!MOODS[mood]) throw new Error(`${line.id}: no such mood "${mood}" (${Object.keys(MOODS).join(', ')})`);
  const notes = line.notes ? [].concat(line.notes) : [defaults.note || 'D3'];
  if (notes.length !== 1 && notes.length !== words.length) throw new Error(`${line.id}: ${notes.length} notes for ${words.length} words ("${say}"): give one note, or one a word`);
  notes.forEach(noteHz);
  if (line.stress && !say.toLowerCase().includes(line.stress.toLowerCase())) throw new Error(`${line.id}: stress "${line.stress}" is not in "${say}"`);
  return {
    id: line.id, text: line.text, say, words, mood,
    match: [...new Set([line.text, ...(line.match || [])])],
    notes: notes.length === 1 ? words.map(() => notes[0]) : notes,
    beats: line.beats ?? null, // (null: the take's own length, to the nearest half beat)
    stress: line.stress || null, // (a piece of `say`: where the beat falls. None: the first word)
    take: line.take || 0, // (bump for another take of the same words: the only way to hear a different reading)
    when: line.when || defaults.when || 'beat',
    priority: line.priority ?? defaults.priority ?? 0,
    bpm: defaults.bpm || 120,
    grid: line.grid ?? defaults.grid ?? 0.25, // (in beats: a word's start is moved to the nearest of these)
    inflect: line.inflect ?? defaults.inflect ?? 0.15,
    halo: line.halo === undefined ? (defaults.halo ?? -16) : line.halo,
    lufs: line.lufs ?? defaults.lufs ?? -16,
    register: line.register || defaults.register || 'near', // ('near': the notes' octave follows the take. 'written': as written)
    voice: { ...(defaults.voice || {}), ...(line.voice || {}) },
  };
}

// The characters ElevenLabs is sent, tag and all: these are what is paid for.
export function sentText(spec) {
  const [tag, end] = MOODS[spec.mood];
  return tag + spec.say.replace(/[.!?]+$/, '') + end;
}

// `voice`: { voice_id, model, voice_settings } (the vault's library.json, with the line's own settings over it).
export function takeHash(spec, voice) {
  return hash({ text: sentText(spec), voice_id: voice.voice_id, model: voice.model, settings: { ...voice.voice_settings, ...spec.voice }, seed: seedOf(spec) });
}
// A seed from the words and the take number: the same line asks for the same reading.
export const seedOf = (spec) => parseInt(hash({ say: spec.say, mood: spec.mood, take: spec.take }).slice(0, 7), 16);

export function clipHash(spec, take) {
  const { notes, beats, stress, bpm, grid, inflect, halo, lufs, register, say } = spec;
  return hash({ take, v: PROC_VERSION, say, notes, beats, stress, bpm, grid, inflect, halo, lufs, register });
}

// What a run will do, before it does it. `has.clip(file)` and `has.raw(takeHash)` say what is on disk.
//   kept     nothing to do
//   process  the take is here: only the processing runs (free)
//   request  one ElevenLabs request, `chars` characters
export function planBatch(specs, manifest, voice, has) {
  const rows = specs.map((spec) => {
    const take = takeHash(spec, voice), clip = clipHash(spec, take), was = manifest?.clips?.[spec.id];
    const state = was && was.hash === clip && has.clip(was.file) ? 'kept' : has.raw(take) ? 'process' : 'request';
    return { spec, take, clip, state, chars: state === 'request' ? sentText(spec).length : 0, file: `${spec.id}-${clip.slice(0, 8)}.mp3` };
  });
  return { rows, chars: rows.reduce((n, r) => n + r.chars, 0), requests: rows.filter((r) => r.state === 'request').length };
}

// The words a clip stands for in the game's own text: lower case, digits kept, everything else a space.
// (voice.mjs has the same line: the page cannot import this file.)
export const norm = (s) => String(s).toLowerCase().replace(/[^a-z0-9]+/g, ' ').trim();
