// 🎙️ rax's trick announcer for the room: Pruttivox counting the cloth's bounces and an air's flips, naming a landed
// trick and summing up a run (rax/trick-calls.mjs, trick-voice.mjs, ball-calls.mjs, raxball-voice.mjs).
//
//   node roblox/titles/rax/calls.mjs                  the lines, the takes still wanted, and (with takes) the sung sounds
//   node roblox/titles/rax/calls.mjs --make <origin>  ask a rax server for the takes not yet here: <origin>/raxball-voice/<key>
//
// The voice. rax has no recording of these lines in its tree: its server asks ElevenLabs for each in Pruttivox
// (raxball-voice.mjs:12 renderSample, the voice PRUTTI_ELEVENLABS_VOICE_ID, with trick-calls.mjs:86 DELIVERY for
// how worked up he is) the first time a room needs it, keeps it (system/backend/voice-sample.mjs), and hands a
// page the take as { mp3, starts } at /raxball-voice/<key> (server.mjs:1536). So `--make` costs the owner
// ElevenLabs characters for every line nobody has yet done in rax, and is not run without their word.
// A take is kept as it came in calls/<key>.json.
//
// The singing. A page does not play the take as it is. It is sung on the line's own notes by AesthetiVox
// (ball-calls.mjs:27 ballBuffer, release-voice.mjs:131 voiceBuffer, trick-calls.mjs:152 callMelody), a one-word
// call gets three plucked notes inside it (ball-calls.mjs:34), and a bounce's count from the second is put
// through the choir that grows with the run (trampoline-clock.mjs:31 bounceChoir, :62 bounceClip). rax's own
// modules do all of that here, on a stand-in for the browser's audio, so a sound is what rax plays:
//
//   vox-<key>      the line: vox-n-7, vox-e-bounce-7, vox-t-2x-backflip-layout, vox-best, vox-record
//   vox-b-<n>      the count n as a bounce's, with the choir (n of 2 or more; the first bounce is vox-n-1)
//
// at rax's level for speech at volume 1 (sfx.mjs:1667: 0.9 and its master), 44.1 kHz, in calls/sung/<name>.f32,
// which sounds.mjs reads. ../sound.mjs uploads them with the rest, and that too is the owner's to run.
//
// What is written:
//   tests/calls-cases.luau     rax's own answers, which tests/calls.luau holds src/shared/Calls.luau to (and
//                              parity.mjs holds this file to rax as it is now)
//   src/shared/CallsBaked.luau each sung sound's seconds, how much of it is heard (ball-calls.mjs:60
//                              audibleDuration) and the volume that brings the uploaded file back to rax's level
//
// A title cannot make a voice, so only so many lines are here; rax itself counts to 999 (trick-calls.mjs:19).
// A line that is not here is not said, as in rax when a take fails (trick-voice.mjs:139).
import { execFileSync } from 'node:child_process';
import { existsSync, mkdirSync, readFileSync, readdirSync, writeFileSync } from 'node:fs';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { awardParts, callLine, callMelody, countKey, endKey, trickKey, TRICK_GAMES, COUNT_MAX } from '../../../rax/trick-calls.mjs';

const COUNTS = 20; // the highest count said, of bounces and of a run summed up
const LINKED = 3; // "backflip", "double …", "triple …" of every flip
const LONG = 5; // and "four …s", "five …s" of the four plain ones
const BOARD = 2; // a board's trick, and two of it linked
const RATE = 44100, MASTER = 1.8, SPEECH = 0.9; // (sounds.mjs RATE, MASTER; sfx.mjs:1667)

const here = name => fileURLToPath(new URL('./' + name, import.meta.url));
const rax = name => readFileSync(new URL('../../../rax/' + name, import.meta.url), 'utf8');

// The tricks the room awards (client/Flip.luau, client/Board.luau), as rax names them.
const FLIPS = ['backflip', 'frontflip', 'sideflip', 'gainer', 'flip'], OPEN = ['', ' full twist', ' layout'];
const many = (n, name) => (n === 1 ? name : n === 2 ? 'double ' + name : n === 3 ? 'triple ' + name : n + 'x ' + name);
export function lines() {
  const keys = [];
  for (let n = 1; n <= COUNTS; n++) keys.push(countKey(n));
  for (let n = TRICK_GAMES.bounce.least; n <= COUNTS; n++) keys.push(endKey('bounce', n));
  keys.push('best', 'record', trickKey('self bop'));
  for (const flip of FLIPS) for (const open of OPEN) for (let n = 1; n <= LINKED; n++) keys.push(trickKey(many(n, flip + open)));
  for (const flip of FLIPS.filter(f => f !== 'gainer')) for (let n = LINKED + 1; n <= LONG; n++) keys.push(trickKey(many(n, flip)));
  for (const trick of ['kickflip', 'heelflip', '360 shove-it', '360 flip']) for (let n = 1; n <= BOARD; n++) keys.push(trickKey(n > 1 ? n + 'x ' + trick : trick));
  if (keys.some(key => !key || !callLine(key))) throw new Error('a line here is not one of rax\'s');
  return keys.map(key => ({ key, ...callLine(key) }));
}
const take = key => here(`calls/${key}.json`);
const choired = () => Array.from({ length: COUNTS - 1 }, (_, i) => i + 2);

// ── rax's own answers, for the tests ─────────────────────────────────────────────────────────────────────────
const NAMES = ['backflip', 'double frontflip layout', 'triple sideflip full twist', 'gainer', 'gainer layout', '4x flip', '5× flip', '12x backflip',
  'self bop', 'kickflip', '2x kickflip', '3x 360 shove-it', '360 flip', 'double jump', 'triple jump', 'slide', 'wall run', '180', 'side dash',
  'double slide', '2x slide', '1x backflip', '1000x flip', '0x flip', 'double double jump', 'moonwalk', '', 'Backflip', ' backflip ', 'double self bop'];
const KEYS = ['n-1', 'n-2', 'n-3', 'n-5', 'n-8', 'n-13', 'n-20', 'n-21', 'n-100', 'n-342', 'n-999', 'e-bounce-2', 'e-bounce-5', 'e-bounce-17', 'e-flip-1', 'e-flip-3',
  'best', 'record', 't-backflip', 't-2x-backflip', 't-3x-flip-layout', 't-4x-flip', 't-7x-frontflip', 't-8x-sideflip-full-twist', 't-self-bop', 't-2x-kickflip', 't-360-shove-it', 't-3x-360-flip',
  't-double-jump', 't-180', 'n-0', 'n-1000', 'n-01', 't-2x-slide', 't-1x-backflip', 't-2x-self-bop', 'e-swim-3', 'e-bounce-0', 't-', 'x', '', 'math-sum'];
function numbers() {
  const voice = rax('trick-voice.mjs'), watch = rax('trick-calls.mjs'), sfx = rax('sfx.mjs');
  const read = (source, pattern, what) => {
    const found = pattern.exec(source);
    if (!found) throw new Error(`rax: ${what} is not where calls.mjs reads it`);
    return found.slice(1).map(Number);
  };
  const [count, , , trick, end, best, record] = read(voice, /const LIFE = \{ count: (\d+), word: (\d+), lesson: (\d+), trick: (\d+), end: (\d+), best: (\d+), record: (\d+) \};/, 'how long a line may wait');
  const volume = read(voice, /const VOLUME = \[([\d.]+), ([\d.]+), ([\d.]+), ([\d.]+)\];/, 'how loud each heat is');
  const [ref] = read(voice, /const refDistance = line\.flight && line\.game === 'alphabet' \? \d+ : (\d+);/, 'the voice\'s distance of full loudness');
  const [gap] = read(voice, /seat\.until = \(voice\.began \?\? current\) \+ duration \+ ([\d.]+);/, 'the breath after a line');
  const [restSeconds, hz] = read(watch, /const NAME_REST = (\d+) \* (\d+);/, 'how long before a plain trick is named again');
  const [far, rolloff] = read(sfx, /distanceModel: 'inverse', refDistance, maxDistance: (\d+), rolloffFactor: ([\d.]+) \}/, 'speech\'s distance law');
  if (hz !== 60) throw new Error('rax: a tick is not a sixtieth');
  return { life: { count: count / 1000, trick: trick / 1000, end: end / 1000, best: best / 1000, record: record / 1000 }, volume, ref, gap, rest: restSeconds, far, rolloff };
}
const q = text => JSON.stringify(text);
function cases() {
  const n = numbers();
  const names = NAMES.map(name => {
    const parts = awardParts(name), key = trickKey(name);
    return `\t\t{ ${q(name)}, ${parts ? `${parts.count}, ${q(parts.base)}, ${q(key)}` : 'false'} },`;
  });
  const keys = KEYS.map(key => {
    const line = callLine(key);
    return `\t\t{ ${q(key)}, ${line && line.kind !== 'lesson' ? `${q(line.kind)}, ${line.count}, ${line.heat}, ${q(line.text)}, ${q(line.game ?? '')}` : 'false'} },`;
  });
  return `-- Made by calls.mjs: rax's own answers (rax/trick-calls.mjs awardParts, trickKey, callLine; trick-voice.mjs; sfx.mjs speech). Do not edit.
--   life     seconds a line may wait for its turn, by its kind (trick-voice.mjs:9 LIFE)
--   volume   how loud the announcer is at each heat, 0 to 3 (trick-voice.mjs:11 VOLUME)
--   ref, far, rolloff   his distance of full loudness, and speech's distance law, in metres (trick-voice.mjs:181, sfx.mjs:1668)
--   gap      the breath after a line, seconds (trick-voice.mjs:186) · rest: seconds before the same plain trick is named again (trick-calls.mjs:201)
--   most     the highest count there is a line for (trick-calls.mjs:19)
--   names    an award's name; then how many it was, of what, and its key; or false: not a trick he can name
--   keys     a key; then its kind, count, heat, the words as they are sent to the voice, and its game; or false: not a line
return {
	life = { count = ${n.life.count}, trick = ${n.life.trick}, ["end"] = ${n.life.end}, best = ${n.life.best}, record = ${n.life.record} },
	volume = { ${n.volume.join(', ')} }, ref = ${n.ref}, far = ${n.far}, rolloff = ${n.rolloff}, gap = ${n.gap}, rest = ${n.rest}, most = ${COUNT_MAX},
	least = { bounce = ${TRICK_GAMES.bounce.least}, flip = ${TRICK_GAMES.flip.least} },
	names = {
${names.join('\n')}
	},
	keys = {
${keys.join('\n')}
	},
}
`;
}
export const FILES = { 'tests/calls-cases.luau': cases };

// ── The sung sounds ──────────────────────────────────────────────────────────────────────────────────────────
// rax's page sings a take with browser things: an OfflineAudioContext to decode it, and a Worker that runs the
// AesthetiVox singer (system/public/aesthetic.computer/lib/aesthetivox-worker.mjs, which rax's server hands out
// at /aesthetivox-worker.mjs: server.mjs:252). Here each is stood in for and rax's own code is run on them:
// FFmpeg decodes to the context's rate, and a Worker is that same file run in this process, a new one a take as in rax.
export function standIns() {
  const buffer = (pcm, sampleRate) => ({ sampleRate, length: pcm.length, duration: pcm.length / sampleRate, numberOfChannels: 1,
    getChannelData: () => pcm, copyToChannel(from) { pcm.set(from); } });
  globalThis.OfflineAudioContext = class {
    constructor(channels, length, sampleRate) { this.sampleRate = sampleRate; }
    async decodeAudioData(bytes) {
      const raw = execFileSync('ffmpeg', ['-v', 'error', '-i', 'pipe:0', '-f', 'f32le', '-ac', '1', '-ar', String(this.sampleRate), 'pipe:1'], { input: Buffer.from(bytes), maxBuffer: 1 << 26 });
      return buffer(new Float32Array(raw.buffer.slice(raw.byteOffset, raw.byteOffset + Math.floor(raw.length / 4) * 4)), this.sampleRate);
    }
    createBuffer(channels, length, sampleRate) { return buffer(new Float32Array(length), sampleRate); }
  };
  const lib = new URL('../../../system/public/aesthetic.computer/lib/', import.meta.url);
  const fetched = globalThis.fetch;
  globalThis.fetch = async (url, ...rest) => {
    if (String(url).startsWith('file:')) {
      const bytes = readFileSync(fileURLToPath(String(url).split('?')[0]));
      return { ok: true, arrayBuffer: async () => bytes.buffer.slice(bytes.byteOffset, bytes.byteOffset + bytes.byteLength) };
    }
    return fetched(url, ...rest);
  };
  let made = 0;
  globalThis.Worker = class {
    constructor() {
      // (The worker file speaks to `self`. One is run at a time, so `self` is this worker while it is asked.)
      this.inside = { postMessage: data => this.onmessage?.({ data }) };
      globalThis.self = this.inside;
      this.loaded = import(new URL('aesthetivox-worker.mjs?take=' + made++, lib).href);
    }
    postMessage(data) { this.loaded.then(() => this.inside.onmessage({ data }), error => this.onerror?.({ preventDefault() {}, error })); }
    terminate() {}
  };
}

function resampled(pcm, from) {
  const out = new Float32Array(Math.round(pcm.length * RATE / from));
  for (let i = 0; i < out.length; i++) {
    const at = i * from / RATE, k = Math.floor(at);
    out[i] = ((pcm[k] || 0) + ((pcm[k + 1] || 0) - (pcm[k] || 0)) * (at - k)) * SPEECH * MASTER;
  }
  return out;
}

async function render() {
  const have = lines().filter(line => existsSync(take(line.key)));
  if (!have.length) return {};
  standIns();
  const [{ ballBuffer, audibleDuration }, { bounceChoir }] = await Promise.all([import('../../../rax/ball-calls.mjs'), import('../../../rax/trampoline-clock.mjs')]);
  mkdirSync(here('calls/sung'), { recursive: true });
  const baked = {};
  const keep = (name, pcm, rate) => {
    const out = resampled(pcm, rate);
    let peak = 0;
    for (const v of out) peak = Math.max(peak, Math.abs(v));
    writeFileSync(here(`calls/sung/${name}.f32`), Buffer.from(out.buffer));
    const heard = audibleDuration({ duration: pcm.length / rate, sampleRate: rate, getChannelData: () => pcm });
    // (../sounds.mjs `wav` brings every file's loudest sample to 0.89: `gain` takes it back.)
    baked[name] = { seconds: +(pcm.length / rate).toFixed(3), heard: +heard.toFixed(3), gain: +(peak / 0.89).toFixed(4) };
  };
  for (const line of have) {
    const data = JSON.parse(readFileSync(take(line.key), 'utf8'));
    if (typeof data?.mp3 !== 'string' || !Array.isArray(data.starts)) throw new Error(`calls/${line.key}.json is not a take`);
    const audio = await ballBuffer(line.key, data, AbortSignal.timeout(60000), undefined);
    const pcm = audio.getChannelData(0);
    keep('vox-' + line.key, pcm, audio.sampleRate);
    // (client.mjs:4958: only a bounce's count, from the second, goes through the choir.)
    if (line.kind === 'count' && line.count >= 2) keep('vox-b-' + line.count, bounceChoir(pcm, audio.sampleRate, line.count), audio.sampleRate);
  }
  return baked;
}

const luauTable = baked => `-- Made by calls.mjs from the takes in calls/ and rax's own singer. Do not edit.
-- A sung line of the announcer's (client/Calls.luau plays them): its seconds, how much of it is heard before its
-- last silence (rax/ball-calls.mjs:60), and the volume that is rax's level for speech at 1 (sfx.mjs:1667).
return {
${Object.entries(baked).map(([name, { seconds, heard, gain }]) => `\t[${q(name)}] = { seconds = ${seconds}, heard = ${heard}, gain = ${gain} },`).join('\n')}
}
`;

// What sounds.mjs adds to the title's sounds: the sung lines that are here, as they were last made.
export function called() {
  const out = {}, dir = here('calls/sung');
  if (!existsSync(dir)) return out;
  for (const file of readdirSync(dir).filter(f => f.endsWith('.f32')).sort()) {
    const raw = readFileSync(`${dir}/${file}`);
    out[file.slice(0, -4)] = new Float32Array(raw.buffer.slice(raw.byteOffset, raw.byteOffset + Math.floor(raw.length / 4) * 4));
  }
  return out;
}

if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href) {
  const all = lines(), wanted = all.filter(line => !existsSync(take(line.key)));
  const make = process.argv.indexOf('--make');
  if (make > 0) {
    const origin = process.argv[make + 1];
    if (!/^https?:\/\/[^/]+$/.test(origin || '')) throw new Error('Usage: node calls.mjs --make <origin of a rax server>');
    mkdirSync(here('calls'), { recursive: true });
    for (const line of wanted) {
      const response = await fetch(`${origin}/raxball-voice/${line.key}`, { signal: AbortSignal.timeout(30000) });
      const clip = response.ok ? await response.json() : null;
      if (!clip?.mp3) { console.log(line.key, 'no take'); continue; }
      writeFileSync(take(line.key), JSON.stringify({ mp3: clip.mp3, starts: clip.starts }));
      console.log(line.key, 'taken', JSON.stringify(line.text));
    }
  }
  for (const [file, made] of Object.entries(FILES)) writeFileSync(here(file), made());
  const baked = await render();
  writeFileSync(here('src/shared/CallsBaked.luau'), luauTable(baked));
  const still = all.filter(line => !existsSync(take(line.key)));
  console.log(`${all.length} lines and ${choired().length} choirs: ${all.length + choired().length} sounds. ${Object.keys(baked).length} sung here.`);
  console.log(`${still.length} takes wanted, ${still.reduce((sum, line) => sum + line.text.length, 0)} characters of Pruttivox if none is kept by rax yet.`);
  if (process.argv.includes('--list')) for (const line of all) console.log(existsSync(take(line.key)) ? ' ' : '·', line.key.padEnd(30), JSON.stringify(line.text), callMelody(line.key).join(' '));
  process.exit(0);
}
