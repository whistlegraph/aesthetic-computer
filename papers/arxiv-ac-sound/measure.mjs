// AC Sound. Use the checked-out scores and engines, with no network or microphone.
// From the repo root: node papers/arxiv-ac-sound/measure.mjs > /tmp/ac-sound.json
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { writeFileSync, mkdirSync, mkdtempSync, readFileSync, rmSync, symlinkSync, existsSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { MENU, loadInstrument, loadFx } from '../../pop/lib/menu.mjs';
import { SONGS, LINES } from '../../rax/drone-sfx.mjs';
import { clockScore } from '../../pop/radio/clock.mjs';
import { SCORE } from '../../system/public/aesthetic.computer/disks/marimbagraph.mjs';
import { encodeSampleToBitmap, decodeBitmapToSample, loadPaintingAsAudio } from '../../system/public/aesthetic.computer/lib/pixel-sample.mjs';

const root = fileURLToPath(new URL('../../', import.meta.url));
const src = path => join(root, path);
const sha = bytes => createHash('sha256').update(bytes).digest('hex');
const files = {};
function read(path) {
  const bytes = readFileSync(src(path));
  files[path] = sha(bytes);
  return bytes.toString();
}
const work = mkdtempSync(join(tmpdir(), 'ac-sound-'));
const run = (path, ...args) => {
  read(path);
  return execFileSync(process.execPath, [src(path), ...args], { cwd: root, encoding: 'utf8' });
};

// Extract both pattern literals independently of the translator's JSON output.
function marimbaba() {
  const lead = read('pop/marimba/marimbaba.np').replace(/#.*$/gm, '').trim().split(/\s+/).map(token => {
    const [pitches, beats] = token.split(':_*');
    assert(Number(beats) > 0, token);
    return [pitches.toLowerCase().split('+').filter(Boolean), Number(beats)];
  });
  const beats = lead.reduce((n, row) => n + row[1], 0);
  const results = [];
  for (const name of ['marimbaba', 'marimbaba-orbit']) {
    const pattern = read('ac-strudel/' + name + '.strudel');
    const [, bpm, meter] = pattern.match(/setcpm\((\d+)\/(\d+)\)/).map(Number);
    const [, literal] = pattern.match(/const melody = mini\(\[([\s\S]*?)\]\.join/);
    const sections = Array.from(literal.matchAll(/'([^']+)'/g), m => m[1].split(/\s+/));
    const entries = sections.flat().map(token => {
      const [p, b] = token.split('@');
      return [p === '~' ? [] : p.replace(/^\[|\]$/g, '').split(','), Number(b)];
    });
    assert.deepEqual(entries, lead, name);
    assert(pattern.includes("melody.s("));
    assert.match(pattern, /\.join\(' '\)\)\.note\(\)\.slow\(24\)/);
    results.push({ name, bpm, meter, sections: sections.length, seconds: beats * 60 / bpm });
  }
  read('system/public/aesthetic.computer/disks/marimbagraph.mjs');
  assert.deepEqual(SCORE.events.map(e => [e.tones.map(t => t.toLowerCase()), e.dur]), lead);
  assert.equal(SCORE.totalBeats, beats);
  const drawing = { bpm: SCORE.bpm, gestures: SCORE.events.filter(e => e.pts).length,
    silent: SCORE.events.filter(e => !e.pts).map(e => [e.start, e.dur]) };
  return { cells: lead.length, beats, rests: lead.filter(([p]) => !p.length).length,
    chords: lead.filter(([p]) => p.length > 1).length, drawing, results };
}

// Use the studio renderer's still-image functions in isolation. Never run
// its video workflow or its writes to the user's Desktop.
function drawings() {
  const renderer = read('pop/marimba/bin/render-whistlegraph.mjs');
  const split = renderer.split('// ── main ──');
  assert.equal(split.length, 2);
  const path = join(work, 'pop/marimba/bin');
  mkdirSync(path, { recursive: true });
  const script = join(path, 'still.mjs');
  writeFileSync(script, split[0] + '\n' + [
    'const size = 600, page = makePage(size);',
    'const geom = { scale: size / SCORE.size, ox: 0, oy: 0 };',
    'for (const e of events) if (e.pts && e.start < Number(process.argv[2]))',
    '  stampGesture(page, size, geom, e, 0, e.total, e.color);',
    'process.stdout.write(pngEncode(page, size, size));'
  ].join('\n'));
  for (const end of [12, 72]) {
    const png = execFileSync(process.execPath, [script, String(end)], { cwd: work });
    assert.equal(PNG.sync.read(png).width, 600);
    writeFileSync(join(process.cwd(), 'marimbagraph-' + end + '.png'), png, { flag: 'wx' });
  }
}

// A row is the complete event together with its lane. Compare multisets, so
// voices sounding at the same moment and duplicate events count independently.
function spatial() {
  const score = suffix => JSON.parse(read('fedac/native/scores/notespatial-native' + suffix + '.nsscore'));
  const stress = score('-gm128-fx-kick'), input = score(''), path = join(work, 'release.nsscore');
  run('pop/notespatial/bin/release-score.mjs', path);
  const edited = JSON.parse(readFileSync(path));
  const summary = s => ({
    seconds: s.dur, lanes: s.lanes.length, chapters: s.movements.length, seats: s.seats,
    events: s.lanes.reduce((n, l) => n + l.events.length, 0),
    programs: new Set(s.lanes.flatMap(l => l.events.map(e => e.gm)).filter(Number.isInteger)).size,
  });
  assert.deepEqual(input.movements, edited.movements);
  assert.deepEqual(stress.movements, input.movements);
  assert.equal(input.dur, edited.dur);
  const diffs = [];
  const key = e => JSON.stringify(Object.entries(e).sort(([a], [b]) => a.localeCompare(b)));
  for (const [i, lane] of input.lanes.entries()) {
    const next = edited.lanes[i];
    assert.equal(next.name, lane.name);
    const delta = new Map();
    for (const [rows, sign] of [[lane.events, -1], [next.events, 1]])
      for (const e of rows) delta.set(key(e), (delta.get(key(e)) || 0) + sign);
    const out = { lane: lane.name, oldOnly: 0, newOnly: 0 };
    for (const diff of delta.values()) diff > 0 ? out.newOnly += diff : out.oldOnly -= diff;
    if (out.oldOnly || out.newOnly) diffs.push(out);
  }
  const identical = summary(input).events - diffs.reduce((n, d) => n + d.oldOnly, 0);
  assert.equal(identical, summary(edited).events - diffs.reduce((n, d) => n + d.newOnly, 0));
  // The noise attack marks the onset of each three-event tap.
  const boundary = input.movements[4].t0;
  const start = Number((boundary - 2.7).toFixed(4));
  function taps(s) {
    return s.lanes.filter(l => l.name.startsWith('tap ')).flatMap(l => l.events)
      .filter(e => e.t >= start && e.t < boundary && e.wave === 'noise' && e.hz === 1000)
      .map(e => Number((e.t - start).toFixed(4))).sort((a,b) => a-b);
  }
  const transition = { start, boundary, input: taps(input), edited: taps(edited) };
  return { stress: summary(stress), input: summary(input), edited: summary(edited), identical, diffs, transition,
    starts: input.movements.map(m => m.t0), outputSha256: sha(readFileSync(path)) };
}

// Run the real, unmodified Rax worker in a fresh browser. Only these in-memory
// routes exist. Record the AudioBuffers before playback, panning or hardware.
async function wrist() {
  const browser = await chromium.launch({ headless: true, channel: process.env.AC_SOUND_BROWSER || 'chrome' });
  try {
    const page = await browser.newPage({ serviceWorkers: 'block' });
    const origin = 'http://127.0.0.1:8398';
    const routes = new Map([['/', { contentType: 'text/html', body: '<title>AC Sound</title>' }]]);
    for (const file of ['rax/drone-sfx.mjs', 'rax/sound-sight.mjs',
      'system/public/aesthetic.computer/lib/aesthetivox-worker.mjs',
      'system/public/aesthetic.computer/lib/aesthetivox.wasm']) {
      const body = readFileSync(src(file));
      files[file] = sha(body);
      routes.set('/' + file.split('/').at(-1), { body,
        contentType: file.endsWith('.wasm') ? 'application/wasm' : 'text/javascript' });
    }
    await page.context().route('**/*', route => {
      const url = new URL(route.request().url());
      const data = url.origin === origin && routes.get(url.pathname);
      return data ? route.fulfill(data) : route.abort();
    });
    await page.goto(origin);
    const buffers = await page.evaluate(async () => {
      const { SONGS, singWristLines } = await import('/drone-sfx.mjs');
      const context = new OfflineAudioContext(1, 1, 24000);
      const signals = [];
      const ids = Object.entries(SONGS).flatMap(([line, parts]) => [line, ...parts.map(() => null)]);
      await new Promise((resolve, reject) => {
        const timer = setTimeout(() => reject(Error('Failed to collect the wrist songs')), 25000);
        singWristLines({ createBuffer(...args) {
          const buffer = context.createBuffer(...args);
          signals.push(buffer);
          if (signals.length === ids.length) { clearTimeout(timer); resolve(); }
          return buffer;
        } });
      });
      return Object.fromEntries(signals.flatMap((b, i) => ids[i]
        ? [[ids[i], { rate: b.sampleRate, pcm: Array.from(b.getChannelData(0)) }]] : []));
    });
    return { buffers, browser: browser.version() };
  } finally { await browser.close(); }
}

// A fresh bake must never replace the studio's cached material. The baker
// resolves its dependencies relative to the script and writes only to out/.
function bake() {
  const bin = join(work, 'pop/raxsfx/bin');
  mkdirSync(bin, { recursive: true });
  for (const name of ['rax', 'system']) symlinkSync(src(name), join(work, name), 'dir');
  const path = 'pop/raxsfx/bin/bake.mjs';
  // Restrict the scratch copy's output loop to the four scored lines. This
  // avoids unrelated media decoders without touching either synthesis path.
  const script = read(path), loop = 'for (const [name, make] of Object.entries(SOUNDS)) {';
  if (script.includes('../sing.mjs')) writeFileSync(join(bin, '..', 'sing.mjs'), read('pop/raxsfx/sing.mjs'));
  assert.equal(script.split(loop).length, 2, 'Check output loop before measuring this baker');
  const names = Object.keys(SONGS).map(key => 'sung-' + key);
  const guard = 'if (!' + JSON.stringify(names) + '.includes(name)) continue;';
  writeFileSync(join(bin, 'bake.mjs'), script.replace(loop, loop + '\n  ' + guard));
  const log = execFileSync(process.execPath, [join(bin, 'bake.mjs')], { cwd: work, encoding: 'utf8' });
  assert.doesNotMatch(log, /skipped/);
  return join(work, 'pop/raxsfx/out');
}

// Feed the same greeting through the recording and generic painting paths.
// Never play the padded signal. Its tail is full-scale negative DC.
async function painting(pcm) {
  const samples = Array.from({ length: pcm.length / 2 }, (_, i) => pcm.readInt16LE(2 * i) / 32768);
  const bitmap = encodeSampleToBitmap(samples);
  const png = PNG.sync.write({ width: bitmap.width, height: bitmap.height, data: Buffer.from(bitmap.pixels) });
  const decoded = PNG.sync.read(png);
  assert.deepEqual(decoded.data, Buffer.from(bitmap.pixels));
  if (process.argv.includes('--bitmap')) process.stdout.write(png);
  const exact = decodeBitmapToSample(bitmap, { sampleLength: samples.length });
  const { sampleData: full } = await loadPaintingAsAudio(bitmap);
  assert.equal(exact.length, samples.length);
  assert.deepEqual(full.slice(0, exact.length), exact);
  const tail = full.slice(exact.length);
  assert(tail.every(x => x === -1));
  const endPixel = Math.floor((samples.length - 1) / 3);
  const last = Array.from(bitmap.pixels.slice(4 * (endPixel - 1), 4 * (endPixel + 2)));
  assert.deepEqual(last, [128,128,128,255, 128,0,0,255, 0,0,0,0]);
  const error = exact.map((x, i) => Math.abs(x - samples[i]));
  const maxAbs = Math.max(...error);
  assert(maxAbs <= 1 / 255);
  return { width: bitmap.width, height: bitmap.height, withLength: exact.length, asPainting: full.length,
    padding: tail.length, lastThreeRGBA: last, rgbaSha256: sha(bitmap.pixels),
    maxAbs, rmsError: Math.sqrt(error.reduce((n, x) => n + x * x, 0) / error.length) };
}

// Compare at the file boundary. Apply exactly the baker's linear 2x rate
// conversion, peak normalization and signed 16-bit rounding to the browser copy.
function encode(pcm) {
  const up = Float32Array.from({ length: (pcm.length - 1) * 2 }, (_, i) => i % 2
    ? (pcm[(i - 1) / 2] + pcm[(i + 1) / 2]) / 2 : pcm[i / 2]);
  const peak = up.reduce((n, s) => Math.max(n, Math.abs(s)), 0);
  assert(peak > 0);
  const gain = .89 / peak;
  return Int16Array.from(up, s => Math.round((s * gain) * 32767));
}
// Verify the public worker against the original export digests. This check
// does not run the studio exporter or claim a second independent export.
async function verifyVoices(expected) {
  const { buffers, browser } = await wrist();
  assert.deepEqual(Object.keys(buffers).sort(), expected.lines.map(l => l.name).sort());
  for (const line of expected.lines) {
    const { rate, pcm } = buffers[line.name];
    assert.equal(rate, 24000);
    assert.equal(pcm.length, line.inputFrames);
    const samples = encode(pcm);
    assert.equal(samples.length, line.frames);
    const bytes = Buffer.alloc(2 * samples.length);
    samples.forEach((sample, i) => bytes.writeInt16LE(sample, 2 * i));
    assert.equal(sha(bytes), line.pcmSha256, line.name + ' differs from the measured export');
    if (line.name === 'hello') assert.deepEqual(await painting(bytes), expected.pixels);
  }
  return { browser, lines: expected.lines.length, pixels: true };
}

async function voices() {
  const dir = bake(), { buffers, browser } = await wrist();
  const lines = [];
  for (const [name, words] of Object.entries(SONGS)) {
    const { pcm, rate } = buffers[name];
    assert.equal(rate, 24000);
    const a = encode(pcm);
    const wav = readFileSync(join(dir, 'sung-' + name + '.wav'));
    const cached = src('pop/raxsfx/out/sung-' + name + '.wav');
    if (existsSync(cached)) console.error(name, 'matches studio cache:', wav.equals(readFileSync(cached)));
    assert.equal(wav.toString('ascii', 36, 40), 'data');
    assert.deepEqual([wav.readUInt16LE(20), wav.readUInt16LE(22), wav.readUInt32LE(24), wav.readUInt16LE(34)], [1, 1, 48000, 16]);
    const frames = wav.readUInt32LE(40) / 2;
    assert.equal(a.length, frames);
    let unequal = 0, maxAbs = 0, shifted = 0;
    for (let i = 0; i < frames; ++i) {
      const b = wav.readInt16LE(44 + i * 2);
      if (a[i] !== b) unequal++;
      if ((i ? a[i - 1] : 0) !== b) shifted++;
      maxAbs = Math.max(maxAbs, Math.abs(a[i] - b));
    }
    assert(shifted > 0);
    lines.push({ name, notes: words.map(([, midi, ms]) => [midi, ms]), inputFrames: pcm.length,
      frames, unequal, maxAbs, shifted, pcmSha256: sha(wav.subarray(44)) });
  }
  const hello = readFileSync(join(dir, 'sung-hello.wav'));
  if (process.argv.includes('--wave')) {
    // Each horizontal unit is 2 ms. Preserve both extrema, including any silence.
    const bars = ['% Generated by measure.mjs --wave from the 48 kHz singing test.'];
    const length = hello.readUInt32LE(40) / 2;
    for (let i = 0; i < length; i += 96) {
      let lo = 32767, hi = -32768;
      for (let j = i; j < Math.min(length, i + 96); ++j) {
        const v = hello.readInt16LE(44 + 2 * j);
        lo = Math.min(lo, v);
        hi = Math.max(hi, v);
      }
      if (lo === hi) continue;
      const x = i / 96;
      bars.push('\\fill[' + (x < 125 ? 'berry' : 'sea') + '] (' + x + ',' +
        (lo / 32768).toFixed(4) + ') rectangle (' + (x + 1) + ',' + (hi / 32768).toFixed(4) + ');');
    }
    process.stdout.write(bars.join('\n') + '\n');
  }
  const pixels = await painting(hello.subarray(44));
  return { browser, phraseCount: Object.keys(LINES).length, lines, pixels };
}

// Give the watch adapter the same three bundled modules that Xcode selects.
// The adapter installs globals and a quiet console. Restore all three after use.
async function watchClock() {
  const targets = ['system/public/aesthetic.computer/disks/song.mjs',
    'pop/teknull/bin/clock-offline-scheduler.mjs', 'system/public/aesthetic.computer/lib/notepat-convert.mjs'];
  const project = readFileSync(src('apple/aesthetic.computer.xcodeproj/project.pbxproj'), 'utf8');
  for (const file of targets) {
    assert(project.includes('../../' + file));
    read(file);
    symlinkSync(src(file), join(work, file.split('/').at(-1)));
  }
  const path = join(work, 'watch-scores.mjs');
  writeFileSync(path, read('apple/watch/watch-scores.mjs'));
  const previous = globalThis.console;
  try {
    await import(pathToFileURL(path));
    return globalThis.watchClock;
  } finally {
    globalThis.console = previous;
    delete globalThis.watchClock;
    delete globalThis.watchSongs;
  }
}

async function controls() {
  const ready = {};
  for (const [group, load] of [['instruments', loadInstrument], ['fx', loadFx]]) {
    ready[group] = Object.keys(MENU[group]);
    for (const id of ready[group]) assert.equal(typeof await load(id), 'function');
  }
  const watch = await watchClock();
  const log = console.log;
  try {
    console.log = () => {}; // the melody parser writes a trace
    const test = '4c4e4g', result = clockScore(test);
    const refused = ['"hello"', '4c*'];
    for (const source of refused) {
      assert.throws(() => clockScore(source), /live Clock/);
      assert.throws(() => watch(source), /full AC player/);
    }
    const compare = [test, '{saw:0.7}3a.._3a]c {square:0.4}2a,2e'].map(source => {
      const a = clockScore(source), b = watch(source);
      const select = s => s.events.map(e => [e.startSec, e.durationSec, e.frequency, e.waveType, e.velocity]);
      assert.equal(a.durationSec, b.durationSec);
      assert.deepEqual(select(a), select(b));
      return { source, seconds: a.durationSec, events: a.events.length };
    });
    const radioOnly = '{harp}4c4e4g';
    assert(clockScore(radioOnly).events.every(e => e.waveType === 'harp'));
    assert.throws(() => watch(radioOnly), /full AC player/);
    return { ...ready, clock: { test, seconds: result.durationSec, tones: result.events.map(e => e.tone), refused, compare, radioOnly } };
  } finally { console.log = log; }
}

try {
  for (const path of ['pop/lib/menu.mjs', 'pop/radio/clock.mjs', 'pop/teknull/bin/clock-offline-scheduler.mjs',
    'system/public/aesthetic.computer/lib/melody-parser.mjs', 'system/public/aesthetic.computer/lib/notepat-convert.mjs',
    'system/public/aesthetic.computer/lib/pixel-sample.mjs']) read(path);
  const verify = process.argv.includes('--verify');
  const expected = verify && JSON.parse(readFileSync(new URL('measurements.json', import.meta.url), 'utf8'));
  const result = { node: process.version, arch: process.arch, os: process.platform,
    marimbaba: marimbaba(), spatial: spatial(), controls: await controls(),
    wrist: verify ? await verifyVoices(expected.wrist) : await voices(), files };
  const tracks = JSON.parse(read('system/public/pop.aesthetic.computer/releases/catalog.json')).tracks;
  result.catalogue = {
    tracks: tracks.length,
    withPiece: tracks.filter(t => t.piece).length,
    withoutPiece: tracks.filter(t => !t.piece).map(t => t.slug),
    ac: tracks.filter(t => t.status === 'ac').map(t => t.slug),
    marimbabaSeconds: tracks.find(t => t.slug === 'marimbaba').duration,
  };
  if (verify) {
    for (const key of ['marimbaba', 'spatial', 'controls', 'catalogue'])
      assert.deepEqual(result[key], expected[key], key);
    console.log('Matched the lead, spatial edit, controls, catalogue, RGB return and ' +
      result.wrist.lines + ' recorded PCM digests in Chrome ' + result.wrist.browser + '.');
  } else if (process.argv.includes('--drawings')) drawings();
  else if (!process.argv.includes('--wave') && !process.argv.includes('--bitmap'))
    process.stdout.write(JSON.stringify(result, null, 2) + '\n');
} finally { rmSync(work, { force: true, recursive: true }); }
