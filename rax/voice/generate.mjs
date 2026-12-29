#!/usr/bin/env node
// 🗣️ generate.mjs — rax's spoken lines, in @jeffrey's ElevenLabs voice, aesthetivoxed
// onto the tower's key (G) and beat (120), as a cache.
//
//   node rax/voice/generate.mjs                what a run would do and cost (asks nothing)
//   node rax/voice/generate.mjs --make         make what is missing (up to --budget characters, 300 unless said)
//   node rax/voice/generate.mjs --make --budget 1200
//   node rax/voice/generate.mjs --make --only grab,wave
//   node rax/voice/generate.mjs --check        whisper reads every clip back (out/report.json)
//   node rax/voice/generate.mjs --play [ids]   afplay the clips in order
//   node rax/voice/generate.mjs --quota        the account's characters left
//
// lines.json → (ElevenLabs, once a take) → out/raw/ → avox.py → clips/<id>-<hash>.mp3 + manifest.json
//
// It lives in rax/voice/ and not in pop/ because what it makes is served by rax
// (server.mjs's allowlist reads this folder's manifest) and its lines are the
// game's own text; it borrows pop's key loader (pop/bin/elevenlabs-key.mjs),
// pop's python (pop/.venv: pyworld, librosa, pyloudnorm) and the voice the vault
// keeps (voice/jeffrey-phonemes/library.json: id, model, settings).
//
// A line already made with the same words and settings is not asked for again
// (cache.mjs: takeHash, clipHash). The key is read from the vault each run and
// is never written anywhere. The page never talks to ElevenLabs: voice.mjs only
// fetches manifest.json and the clips.
import { readFileSync, writeFileSync, existsSync, mkdirSync, readdirSync, unlinkSync, appendFileSync } from 'node:fs';
import { execFileSync, spawnSync } from 'node:child_process';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { hash, resolveLine, sentText, seedOf, planBatch, norm, inKey } from './cache.mjs';
import { productClips } from '../times-voice.mjs';

const HERE = dirname(fileURLToPath(import.meta.url)), ROOT = resolve(HERE, '../..');
const VAULT = process.env.AC_VAULT || join(ROOT, 'aesthetic-computer-vault');
const OUT = join(HERE, 'out'), RAW = join(OUT, 'raw'), CLIPS = join(HERE, 'clips'), MANIFEST = join(HERE, 'manifest.json');
const PY = join(ROOT, 'pop/.venv/bin/python');
const FFMPEG = 'ffmpeg';
const args = process.argv.slice(2), flag = (n) => args.includes(`--${n}`);
const value = (n, d) => (args.includes(`--${n}`) ? args[args.indexOf(`--${n}`) + 1] : d);
const only = value('only', null)?.split(',');

const source = JSON.parse(readFileSync(join(HERE, 'lines.json'), 'utf8'));
const specs = source.lines.map((l) => resolveLine(l, source.defaults));
{ const seen = new Set(); for (const s of specs) { if (seen.has(s.id)) throw new Error(`two lines are called ${s.id}`); seen.add(s.id); } }
for (const s of specs) for (const n of s.notes) if (!inKey(n, source.defaults.key || 'G')) console.warn(`  (${s.id}: ${n} is not in ${source.defaults.key} pentatonic)`);
const manifest = existsSync(MANIFEST) ? JSON.parse(readFileSync(MANIFEST, 'utf8')) : { clips: {} };
// (what avox.py measured of each clip — pitch against the notes, words against the grid, the ratios — stays here, out of what the page fetches)
const MEASURES = join(OUT, 'measures.json');
const measures = existsSync(MEASURES) ? JSON.parse(readFileSync(MEASURES, 'utf8')) : {};
for (const [id, c] of Object.entries(manifest.clips)) if (c.measure) { measures[id] = c.measure; delete c.measure; }

async function key() { return (await import(join(ROOT, 'pop/bin/elevenlabs-key.mjs'))).elevenLabsKey(); }
async function quota() {
  const r = await fetch('https://api.elevenlabs.io/v1/user/subscription', { headers: { 'xi-api-key': await key() } });
  if (!r.ok) throw new Error(`ElevenLabs said ${r.status} to the quota`);
  const j = await r.json();
  return { used: j.character_count, limit: j.character_limit, left: j.character_limit - j.character_count };
}
function voice() {
  const f = join(VAULT, 'voice/jeffrey-phonemes/library.json');
  if (!existsSync(f)) return null;
  const { voice_id, model, voice_settings } = JSON.parse(readFileSync(f, 'utf8'));
  return { voice_id, model, voice_settings };
}

if (flag('quota')) { console.log(await quota()); process.exit(0); }

if (flag('play')) {
  const ids = args.slice(args.indexOf('--play') + 1).filter((a) => !a.startsWith('--'));
  for (const id of ids.length ? ids : Object.keys(manifest.clips)) {
    const c = manifest.clips[id];
    if (!c) { console.log(`  no clip called ${id}`); continue; }
    console.log(`  ${id.padEnd(28)} ${c.dur.toFixed(2)} s  "${c.text}"`);
    spawnSync('afplay', [join(HERE, c.file)]);
    spawnSync('sleep', ['0.25']);
  }
  process.exit(0);
}

if (flag('check')) {
  const model = process.env.WHISPER_MODEL || join(process.env.HOME, 'Models/ggml-large-v3-turbo-q5_0.bin');
  if (!existsSync(model) || spawnSync('which', ['whisper-cli']).status !== 0) { console.log('no whisper-cli or model here: nothing read back'); process.exit(1); }
  mkdirSync(OUT, { recursive: true });
  const rows = [];
  for (const [id, c] of Object.entries(manifest.clips)) {
    if (only && !only.includes(id)) continue;
    const wav = join(OUT, 'check.wav');
    // (a second of quiet either side: whisper does badly with a clip that is all word)
    execFileSync(FFMPEG, ['-loglevel', 'error', '-y', '-i', join(HERE, c.file), '-af', 'adelay=600,apad=pad_dur=0.8', '-ar', '16000', '-ac', '1', wav]);
    const heard = spawnSync('whisper-cli', ['-m', model, '-l', 'en', '-np', '-nt', '--prompt', 'rax, a game: grab, blast, pat, wave, kill.', '-f', wav], { encoding: 'utf8' }).stdout.trim().replace(/\s+/g, ' ');
    // (whisper writes digits for numbers and "rax" for "racks": either spelling of a word counts, and so do words it ran together)
    const spell = (s) => norm(s).split(' ').flatMap((w) =>
      /^\d+$/.test(w) && manifest.clips[w] ? norm(manifest.clips[w].text).split(' ') : w === '0' ? 'zero' : w);
    const want = spell(c.say || c.text), shown = spell(c.text), got = spell(heard), run = got.join('');
    const hit = want.filter((w, i) => got.includes(w) || got.includes(shown[i]) || run.includes(w)).length;
    rows.push({ id, want: want.join(' '), heard, recall: +(hit / want.length).toFixed(2) });
    console.log(`  ${hit === want.length ? 'ok ' : '?? '} ${id.padEnd(28)} ${String(hit).padStart(2)}/${want.length}  ${heard}`);
  }
  writeFileSync(join(OUT, 'report.json'), JSON.stringify(rows, null, 1) + '\n');
  const whole = rows.filter((r) => r.recall === 1).length;
  console.log(`\n${whole}/${rows.length} read back whole (rax/voice/out/report.json). whisper is not an ear: a short word alone is often misread.`);
  process.exit(0);
}

// —— the plan ——
const v = voice();
if (!v) { console.log(`the voice is not here (${join(VAULT, 'voice/jeffrey-phonemes/library.json')}): nothing can be asked for`); }
const chosen = specs.filter((s) => !only || only.includes(s.id));
const plan = planBatch(chosen, flag('force') ? { clips: {} } : manifest, v || { voice_id: 'none', model: 'none', voice_settings: {} }, {
  clip: (file) => existsSync(join(HERE, file)),
  raw: (h) => existsSync(join(RAW, `${h}.mp3`)) && existsSync(join(RAW, `${h}.json`)),
});
const budget = Number(value('budget', 300));
for (const r of plan.rows) if (r.state !== 'kept') console.log(`  ${r.state.padEnd(8)} ${r.spec.id.padEnd(28)} ${r.chars ? String(r.chars).padStart(3) + ' ch  ' + JSON.stringify(sentText(r.spec)) : ''}`);
console.log(`${plan.rows.filter((r) => r.state === 'kept').length} kept · ${plan.rows.filter((r) => r.state === 'process').length} to process (free) · ${plan.requests} to ask for: ${plan.chars} characters`);
if (!flag('make')) { if (plan.requests || plan.rows.some((r) => r.state === 'process')) console.log('(nothing made: add --make)'); process.exit(0); }
if (plan.chars > budget) { console.log(`that is over this run's budget of ${budget} characters: nothing asked. Say --budget ${plan.chars} to allow it.`); process.exit(2); }
if (plan.requests && !v) process.exit(2);

// —— the takes: one request a line, kept raw with its character timings ——
mkdirSync(RAW, { recursive: true }); mkdirSync(CLIPS, { recursive: true });
let before = null, spent = 0;
if (plan.requests) {
  before = await quota().catch(() => null);
  if (before) console.log(`account: ${before.left} characters left`);
  if (before && before.left < plan.chars) { console.log('not enough left on the account: nothing asked'); process.exit(2); }
  const k = await key();
  for (const r of plan.rows.filter((x) => x.state === 'request')) {
    const text = sentText(r.spec);
    let res;
    for (let a = 0; a < 4; a++) {
      res = await fetch(`https://api.elevenlabs.io/v1/text-to-speech/${v.voice_id}/with-timestamps?output_format=mp3_44100_128`, {
        method: 'POST', headers: { 'xi-api-key': k, 'content-type': 'application/json' },
        body: JSON.stringify({ text, model_id: v.model, voice_settings: { ...v.voice_settings, ...r.spec.voice }, seed: seedOf(r.spec) }),
      });
      if (res.ok || (res.status !== 429 && res.status < 500)) break;
      await new Promise((d) => setTimeout(d, 1500 * (a + 1)));
    }
    if (!res.ok) { console.log(`  ${r.spec.id}: ElevenLabs said ${res.status}: ${(await res.text()).slice(0, 200)}`); r.state = 'failed'; continue; }
    const j = await res.json();
    writeFileSync(join(RAW, `${r.take}.mp3`), Buffer.from(j.audio_base64, 'base64'));
    writeFileSync(join(RAW, `${r.take}.json`), JSON.stringify({ id: r.spec.id, text, ...j.alignment }) + '\n');
    appendFileSync(join(OUT, 'ledger.jsonl'), JSON.stringify({ at: new Date().toISOString(), id: r.spec.id, take: r.take, chars: text.length }) + '\n');
    spent += text.length; r.state = 'process'; r.asked = text.length;
    console.log(`  asked    ${r.spec.id} (${text.length})`);
  }
  const after = await quota().catch(() => null);
  if (before && after) console.log(`account: ${after.used - before.used} characters taken by this run (${spent} sent), ${after.left} left`);
}

// —— the aesthetivox: every take that is here and not yet a clip ——
const todo = plan.rows.filter((r) => r.state === 'process');
if (todo.length) {
  const batch = join(OUT, 'batch.json');
  writeFileSync(batch, JSON.stringify(todo.map((r) => ({
    id: r.spec.id, raw: join(RAW, `${r.take}.mp3`), alignment: join(RAW, `${r.take}.json`), say: r.spec.say, notes: r.spec.notes, beats: r.spec.beats,
    stress: r.spec.stress, bpm: r.spec.bpm, grid: r.spec.grid, inflect: r.spec.inflect, halo: r.spec.halo, lufs: r.spec.lufs, register: r.spec.register,
    wav: join(OUT, 'wav', `${r.spec.id}.wav`), mp3: join(CLIPS, r.file),
  }))));
  const run = spawnSync(PY, [join(HERE, 'avox.py'), batch], { encoding: 'utf8', maxBuffer: 1 << 26, stdio: ['ignore', 'pipe', 'inherit'] });
  if (run.status !== 0) { console.log('avox.py failed: the manifest is as it was'); process.exit(1); }
  const made = Object.fromEntries(JSON.parse(run.stdout).map((m) => [m.id, m]));
  const ledger = existsSync(join(OUT, 'ledger.jsonl')) ? readFileSync(join(OUT, 'ledger.jsonl'), 'utf8').trim().split('\n').map((l) => JSON.parse(l)) : [];
  for (const r of todo) {
    const m = made[r.spec.id];
    if (!m || m.error) { console.log(`  ${r.spec.id}: ${m?.error || 'nothing came back'}`); continue; }
    const { spec } = r;
    manifest.clips[spec.id] = {
      file: `clips/${r.file}`, text: spec.text, ...(spec.say !== spec.text ? { say: spec.say } : {}), match: spec.match.map(norm),
      dur: m.dur, head: m.head, stress: m.stress, words: m.words, notes: spec.notes, octave: m.measure.octave, when: spec.when, priority: spec.priority,
      hash: r.clip, chars: ledger.filter((l) => l.take === r.take).reduce((n, l) => n + l.chars, 0) || manifest.clips[spec.id]?.chars || sentText(spec).length,
    };
    measures[spec.id] = m.measure;
    console.log(`  made     ${spec.id.padEnd(28)} ${m.dur.toFixed(2)} s  stress ${m.stress.toFixed(3)}  cents ${JSON.stringify(m.measure.cents)}  off grid ${JSON.stringify(m.measure.offgrid_ms)} ms`);
  }
}

// —— the manifest: in the lines' own order, without what is no longer a line; clips nothing names are removed ——
const ids = new Set(specs.map((s) => s.id));
const clips = Object.fromEntries(specs.filter((s) => manifest.clips[s.id]).map((s) => [s.id, manifest.clips[s.id]]));
// A right pad gets both the product and the next question in one flight.
// Shorten the finished AesthetiVox clips locally, keeping the sung pitches.
const quick = new Set(['the-answer-is', 'times']);
for (let a = 1; a <= 12; a++) for (let b = 1; b <= 12; b++)
  for (const id of productClips(a * b)) quick.add(id);
for (const id of quick) {
  const c = clips[id];
  if (!c) continue;
  const key = 'quick-' + id, tempo = c.dur > 1 ? 1.96 : c.dur > 0.7 ? 1.88 : 1.65;
  const digest = hash({ source: c.hash, tempo }), file = 'clips/' + key + '-' + digest.slice(0, 8) + '.mp3';
  const old = manifest.clips[key];
  ids.add(key);
  if (old?.hash === digest && existsSync(join(HERE, file))) { clips[key] = old; continue; }
  execFileSync(FFMPEG, ['-nostdin', '-loglevel', 'error', '-y', '-i', join(HERE, c.file), '-map_metadata', '-1',
    '-af', 'atempo=' + tempo, '-c:a', 'libmp3lame', '-b:a', '80k', join(HERE, file)]);
  const pcm = execFileSync(FFMPEG, ['-nostdin', '-loglevel', 'error', '-i', join(HERE, file), '-ar', '44100', '-ac', '1', '-f', 's16le', '-']);
  clips[key] = { file, text: c.text, dur: +(pcm.length / 88200).toFixed(4), head: +(c.head / tempo).toFixed(4),
    stress: +(c.stress / tempo).toFixed(4), when: 'now', hash: digest, chars: 0 };
}
const next = { about: 'rax/voice/generate.mjs writes this from lines.json. voice.mjs reads it. Do not edit by hand.', bpm: source.defaults.bpm, key: source.defaults.key, clips };
// (one clip a line: a new line of the game is one line of this file's diff)
writeFileSync(MANIFEST, `{\n "about": ${JSON.stringify(next.about)},\n "bpm": ${next.bpm},\n "key": ${JSON.stringify(next.key)},\n "clips": {\n${Object.entries(clips).map(([id, c]) => `  ${JSON.stringify(id)}: ${JSON.stringify(c)}`).join(',\n')}\n }\n}\n`);
mkdirSync(OUT, { recursive: true });
writeFileSync(MEASURES, JSON.stringify(measures, null, 1) + '\n');
const named = new Set(Object.values(clips).map((c) => c.file.replace('clips/', '')));
for (const f of existsSync(CLIPS) ? readdirSync(CLIPS) : []) if (f.endsWith('.mp3') && !named.has(f)) unlinkSync(join(CLIPS, f));
const bytes = [...named].reduce((n, f) => n + (existsSync(join(CLIPS, f)) ? readFileSync(join(CLIPS, f)).length : 0), 0);
console.log(`${Object.keys(clips).length}/${ids.size} lines have a clip · ${(bytes / 1024).toFixed(0)} KB · ${spent} characters asked for this run`);
