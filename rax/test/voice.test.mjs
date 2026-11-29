// 🗣️ rax's voice: the parts that need no sound and no network.
//   node --test rax/test/voice.test.mjs
import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync, existsSync } from 'node:fs';
import { norm, phraseFor, nextGrid, plan, Turns, headOf, createVoice } from '../voice.mjs';
import { resolveLine, sentText, takeHash, clipHash, planBatch, noteHz, inKey, hash, MOODS, norm as normGen } from '../voice/cache.mjs';

const VOICE = { voice_id: 'v', model: 'm', voice_settings: { stability: 0.65 } };
const D = { bpm: 120, key: 'G', mood: 'calm' };
const M = { clips: {
  'wait-for-wave': { text: 'wait for wave', match: ['wait for wave'], dur: 1.25, stress: 0.13 },
  wave: { text: 'wave', match: ['wave'], dur: 0.75, stress: 0.04 },
  'on-the-bell': { text: 'on the bell', match: ['on the bell'], dur: 1, stress: 0.4 },
  3: { text: 'three', match: ['three', '3'], dur: 0.5, stress: 0.18 },
  break: { text: 'break', match: ['break'], dur: 0.75, stress: 0.08 },
  'brass-molar': { text: 'Brass Molar', match: ['brass molar'], dur: 1.25, stress: 0.16 },
  'rax-kill': { text: 'rax kill', say: 'racks kill', match: ['rax kill'], dur: 1.5, stress: 0.15, when: 'now', priority: 2 },
} };

test('the generator and the page agree on what a word is', () => {
  for (const s of ['Blast the red heads!', 'sign-in failed: reload to try again', 'wave 3', '  ']) assert.equal(norm(s), normGen(s));
  assert.equal(norm('sign-in failed: reload'), 'sign in failed reload');
});

test('a line: defaults under it, one note or one a word, what is sent', () => {
  const s = resolveLine({ id: 'rax-kill', text: 'rax kill', say: 'racks kill', mood: 'shout', notes: ['G3', 'D3'] }, D);
  assert.deepEqual(s.words, ['racks', 'kill']);
  assert.equal(sentText(s), '[shouting] racks kill!');
  assert.deepEqual(resolveLine({ id: 'a', text: 'tap to stand', notes: ['B2'] }, D).notes, ['B2', 'B2', 'B2']);
  assert.equal(sentText(resolveLine({ id: 'a', text: 'wave' }, D)), `${MOODS.calm[0]}wave.`);
  assert.throws(() => resolveLine({ id: 'a', text: 'tap to stand', notes: ['B2', 'D3'] }, D), /2 notes for 3 words/);
  assert.throws(() => resolveLine({ id: 'Bad Id', text: 'x' }, D), /bad id/);
  assert.throws(() => resolveLine({ id: 'a', text: 'x', mood: 'operatic' }, D), /no such mood/);
  assert.throws(() => resolveLine({ id: 'a', text: 'on the bell', stress: 'gong' }, D), /stress/);
});

test('notes: Hz, and the tower\'s key', () => {
  assert.ok(Math.abs(noteHz('G3') - 196) < 0.01); // (the bell's base, sfx.mjs)
  assert.ok(Math.abs(noteHz('G4') - 392) < 0.01); // (the tick's)
  assert.deepEqual(['G2', 'A2', 'B2', 'D3', 'E3'].map((n) => inKey(n, 'G')), [true, true, true, true, true]);
  assert.deepEqual(['C3', 'F#3', 'Bb2'].map((n) => inKey(n, 'G')), [false, false, false]);
});

test('the cache: the same line is the same hash; words ask again, notes only re-process', () => {
  const line = { id: 'grab', text: 'grab', notes: ['D3'] };
  const a = resolveLine(line, D), b = resolveLine({ ...line }, D);
  assert.equal(takeHash(a, VOICE), takeHash(b, VOICE));
  assert.equal(hash({ a: 1, b: [2, 3] }), hash({ b: [2, 3], a: 1 })); // (key order does not matter)
  const noted = resolveLine({ ...line, notes: ['E3'] }, D);
  assert.equal(takeHash(noted, VOICE), takeHash(a, VOICE)); // a note is not part of the request
  assert.notEqual(clipHash(noted, takeHash(noted, VOICE)), clipHash(a, takeHash(a, VOICE)));
  for (const change of [{ text: 'grab it' }, { mood: 'shout' }, { take: 1 }, { voice: { speed: 0.9 } }]) assert.notEqual(takeHash(resolveLine({ ...line, ...change }, D), VOICE), takeHash(a, VOICE), JSON.stringify(change));
  assert.notEqual(takeHash(a, { ...VOICE, model: 'other' }), takeHash(a, VOICE));
});

test('a run: nothing asked for what is kept, one request for a new line, none where the take is here', () => {
  const specs = [{ id: 'grab', text: 'grab' }, { id: 'wave', text: 'wave' }, { id: 'new', text: 'a new line' }].map((l) => resolveLine(l, D));
  const hashes = specs.map((s) => { const t = takeHash(s, VOICE); return [t, clipHash(s, t)]; });
  const manifest = { clips: { grab: { hash: hashes[0][1], file: 'clips/grab.mp3' }, wave: { hash: 'stale', file: 'clips/wave.mp3' } } };
  const p = planBatch(specs, manifest, VOICE, { clip: (f) => f === 'clips/grab.mp3', raw: (h) => h === hashes[1][0] });
  assert.deepEqual(p.rows.map((r) => r.state), ['kept', 'process', 'request']);
  assert.equal(p.requests, 1);
  assert.equal(p.chars, sentText(specs[2]).length);
  // a kept line whose file has gone is made again
  assert.equal(planBatch(specs, manifest, VOICE, { clip: () => false, raw: () => false }).rows[0].state, 'request');
});

test('a line nobody recorded whole is put together from the longest clips that fit', () => {
  assert.deepEqual(phraseFor('wait for wave 3 on the bell', M), ['wait-for-wave', '3', 'on-the-bell']);
  assert.deepEqual(phraseFor('wave 3', M), ['wave', '3']);
  assert.deepEqual(phraseFor('break Brass Molar', M), ['break', 'brass-molar']);
  assert.deepEqual(phraseFor('rax kill!', M), ['rax-kill']); // (matched by what the game shows, not by "racks")
  assert.deepEqual(phraseFor('on-the-bell', M), ['on-the-bell']); // an id is itself
  assert.equal(phraseFor('wait for wave 4 on the bell', M), null); // no "4": not said at all
  assert.equal(phraseFor('', M), null);
  assert.equal(phraseFor('grab', null), null);
});

test('the grid: the next beat of the shared clock', () => {
  assert.equal(nextGrid(1000, 500), 1000);
  assert.equal(nextGrid(1001, 500), 1500);
  assert.equal(nextGrid(1499.9, 500), 1500);
  assert.equal(nextGrid(1700, 1000), 2000);
  assert.equal(nextGrid(1700, 250), 1750);
  assert.equal(nextGrid(1010, 500, 100), 1100);
});

test('a clip is started early by its stress, so the syllable is on the beat', () => {
  const [a] = plan([{ id: 'on-the-bell', dur: 1, stress: 0.4 }], { now: 10_020, when: 'beat' });
  assert.equal(a.land, 10_500); // 10 020 + 30 lead + 400 stress = 10 450 → the beat at 10 500
  assert.equal(a.start, 10_100);
  assert.equal(a.end, 11_100);
  // too close to this beat to get the stress onto it: the next
  assert.equal(plan([{ id: 'x', dur: 1, stress: 0.4 }], { now: 10_200, when: 'beat' })[0].land, 11_000);
  assert.equal(plan([{ id: 'x', dur: 1, stress: 0.4 }], { now: 10_200, when: 'second' })[0].land, 11_000);
  assert.equal(plan([{ id: 'x', dur: 1, stress: 0.1 }], { now: 10_200, when: 'half' })[0].land, 10_500);
  // 'now': at once, whatever the clock says
  assert.equal(plan([{ id: 'x', dur: 1, stress: 0.4 }], { now: 10_200, when: 'now' })[0].start, 10_230);
});

test('an exact instant: on it, or started inside the clip, or not at all', () => {
  const c = [{ id: '3', dur: 0.5, stress: 0.18 }];
  assert.deepEqual(plan(c, { now: 9_700, when: 10_000 })[0], { id: '3', start: 9_820, land: 10_000, end: 10_320, skip: 0 });
  const late = plan(c, { now: 9_850, when: 10_000 })[0]; // 150 ms ahead, as the tower's tick is: 60 ms of the lead-in is skipped
  assert.equal(late.start, 9_880); assert.equal(late.skip, 60); assert.equal(late.land, 10_000);
  assert.equal(plan(c, { now: 10_100, when: 10_000 }), null); // the instant has gone
});

test('several clips: each next stress on the half beat after the one before is done', () => {
  const s = plan([{ id: 'wait-for-wave', dur: 1.25, stress: 0.13 }, { id: '3', dur: 0.5, stress: 0.18 }, { id: 'on-the-bell', dur: 1, stress: 0.4 }], { now: 20_000, when: 'beat' });
  assert.equal(s[0].land, 20_500);
  for (const [i, c] of s.entries()) {
    assert.equal(c.land % 250, 0, `${c.id} lands on the grid`);
    if (i) assert.ok(c.start >= s[i - 1].end - 40 && c.start < s[i - 1].end - 40 + 250, `${c.id} follows on without a hole`);
  }
});

test('turns: one voice, in order; a key replaces; the stale are never said; priority cuts in', () => {
  const t = new Turns();
  assert.equal(t.add({ ids: ['a'], key: 'goal' }, 0), 'queued');
  t.add({ ids: ['b'], key: 'goal' }, 10); // the goal changed before it was said
  t.add({ ids: ['c'] }, 20);
  assert.deepEqual(t.waiting.map((l) => l.ids[0]), ['b', 'c']);
  const first = t.next(30);
  assert.equal(first.ids[0], 'b');
  t.began(first, 1000);
  assert.equal(t.next(500), null); // b is being said
  assert.equal(t.add({ ids: ['low'] }, 500), 'queued');
  assert.equal(t.add({ ids: ['kill'], priority: 2 }, 600), 'cut');
  assert.equal(t.waiting[0].ids[0], 'kill'); // and it is first in line
  assert.equal(t.drop('goal'), true); // b, being said, was the goal: the caller stops it
  t.stop();
  assert.equal(t.next(700).ids[0], 'kill');
  assert.equal(t.next(700).ids[0], 'c');
  // 'low' was asked at 500 with 4 s to live
  assert.equal(t.next(4600), null);
  assert.equal(t.waiting.length, 0);
});

test('turns: a line for an exact instant is dropped once the instant has gone; an undecoded line lets the next by', () => {
  const t = new Turns();
  t.add({ ids: ['3'], when: 10_000 }, 9_000);
  assert.equal(t.next(10_001), null);
  t.add({ ids: ['slow'] }, 0); t.add({ ids: ['ready'] }, 0);
  assert.equal(t.next(10, (l) => l.ids[0] === 'ready').ids[0], 'ready');
  assert.equal(t.waiting[0].ids[0], 'slow');
  assert.equal(t.drop(), false); assert.equal(t.waiting.length, 0);
});

test('where a decoded clip starts', () => {
  const s = new Float32Array(1000); s[441] = 0.2;
  assert.equal(headOf(s, 44100), 0.01);
  assert.equal(headOf(new Float32Array(10), 44100), null);
});

// A stand-in AudioContext: enough to see what the player schedules.
function rig({ manifest = M, clockAt = 100_020 } = {}) {
  const started = [], fetched = [];
  const audio = {
    state: 'running', currentTime: 50, destination: {},
    createGain: () => ({ gain: { value: 1, cancelScheduledValues() {}, setValueAtTime() {}, linearRampToValueAtTime() {} }, connect() {} }),
    createBufferSource: () => ({ connect() {}, start(at, offset) { started.push({ id: this.buffer.id, at: +at.toFixed(3), offset }); }, stop() { started.push({ stop: this.buffer.id }); } }),
    decodeAudioData: async (b) => ({ id: b.id, duration: manifest.clips[b.id].dur, sampleRate: 1000, getChannelData: () => { const s = new Float32Array(50); s[Math.round((manifest.clips[b.id].head || 0) * 1000)] = 1; return s; } }),
  };
  const fetcher = async (u) => {
    fetched.push(String(u).split('/voice/')[1]);
    if (String(u).endsWith('manifest.json')) return { ok: true, json: async () => manifest };
    const id = Object.keys(manifest.clips).find((k) => String(u).endsWith(manifest.clips[k].file));
    return { ok: !!id, arrayBuffer: async () => ({ id }) };
  };
  const state = { now: clockAt };
  const voice = createVoice({ audio: () => audio, clock: () => state.now, base: new URL('http://rax.test/voice/'), fetcher });
  return { voice, started, fetched, audio, state };
}
const files = (m) => ({ clips: Object.fromEntries(Object.entries(m.clips).map(([k, c]) => [k, { ...c, file: `clips/${k}.mp3` }])) });
const settle = () => new Promise((r) => setTimeout(r, 20));

test('the player: fetches only its own files, lazily, and lands the stress on the beat of the clock', async () => {
  const { voice, started, fetched, state } = rig({ manifest: files(M) });
  assert.deepEqual(fetched, []); // nothing until something is said
  assert.equal(voice.say('wait for wave 3 on the bell'), true);
  await settle();
  assert.deepEqual(fetched, ['manifest.json', 'clips/wait-for-wave.mp3', 'clips/3.mp3', 'clips/on-the-bell.mp3']);
  assert.deepEqual(started.map((s) => s.id), ['wait-for-wave', '3', 'on-the-bell']);
  // the clock read 100 020 at audio time 50: the beat at 100 500 is audio 50.48, and the stress is 0.13 in
  assert.equal(started[0].at, +(50 + (100_500 - 130 - state.now) / 1000).toFixed(3));
  assert.equal(voice.speaking, true);
  assert.equal(voice.say('wait for wave 9 on the bell'), false); // no "nine" in this manifest
  voice.drop();
});

test('the player: the goal is said once, a changed goal takes the old one back, a shout cuts in', async () => {
  const { voice, started, state } = rig({ manifest: files(M) });
  await voice.warm();
  const goal = { text: 'break Brass Molar' };
  assert.equal(voice.goal(goal), goal); // (handed back: it wraps the expression)
  for (let i = 0; i < 5; i++) voice.goal(goal);
  await settle();
  assert.deepEqual(started.map((s) => s.id), ['break', 'brass-molar']);
  voice.say('rax kill'); // priority 2, 'now', from the manifest
  await settle();
  assert.ok(started.some((s) => s.stop === 'break'), 'the goal was cut off');
  assert.equal(started.at(-1).id, 'rax-kill');
  assert.equal(started.at(-1).at, 50.03); // at once: 30 ms ahead on the audio clock
  // back to the same goal straight after the shout: not said again so soon
  const n = started.length;
  voice.goal({ text: 'rax kill!' }); voice.goal(goal);
  await settle();
  assert.equal(started.filter((s) => s.id === 'break').length, 1);
  state.now += 20_000; voice.drop();
  voice.goal(null); voice.goal(goal);
  await settle();
  assert.equal(started.filter((s) => s.id === 'break').length, 2);
  assert.ok(started.length > n);
  voice.drop();
});

test('the player: silent, and nothing saved up, without sound', async () => {
  const { voice, started, audio, fetched } = rig({ manifest: files(M) });
  audio.state = 'suspended';
  assert.equal(voice.say('wave'), false);
  voice.goal({ text: 'wave' });
  await settle();
  assert.deepEqual(started, []); assert.deepEqual(fetched, []);
  audio.state = 'running';
  voice.goal({ text: 'wave' }); // the goal standing when sound comes is said
  await settle();
  assert.deepEqual(started.map((s) => s.id), ['wave']);
  voice.drop();
});

test('the batch on disk: every line of lines.json has its clip, and the game\'s own goals can all be said', { skip: !existsSync(new URL('../voice/manifest.json', import.meta.url)) }, () => {
  const manifest = JSON.parse(readFileSync(new URL('../voice/manifest.json', import.meta.url), 'utf8'));
  const source = JSON.parse(readFileSync(new URL('../voice/lines.json', import.meta.url), 'utf8'));
  for (const l of source.lines) {
    const c = manifest.clips[l.id];
    assert.ok(c, `${l.id} has a clip`);
    assert.ok(existsSync(new URL(`../voice/${c.file}`, import.meta.url)), `${c.file} is there`);
    assert.ok(c.stress >= 0 && c.stress < c.dur, `${l.id}: the stress is inside the clip`);
  }
  // what client.mjs puts over the crosshair (its `goal:` near the end of the file)
  const goals = ['tap for the scores', 'tap when ready', 'tap to stand', 'standing', 'double kill!', 'multi kill!', 'mega kill!', 'giga kill!', 'tera kill!', 'rax kill!',
    'rax cannot be reached: click to retry', 'rax is restarting: back in a moment', 'connecting to rax', 'sign-in did not go through: trying again', 'sign-in failed: reload to try again',
    'still signing in: rax just restarted', 'signing in', 'hold home to play', 'click to play', 'new rax shipping', 'rax is coming back', 'grab', 'break Brass Molar', 'break the boss', 'blast the red heads!',
    ...Array.from({ length: 10 }, (_, i) => `wait for wave ${i + 1} on the bell`), ...Array.from({ length: 10 }, (_, i) => `${i + 1}`)];
  for (const g of goals) assert.ok(phraseFor(g, manifest), `"${g}" can be said`);
  assert.equal(phraseFor('wait for wave 11 on the bell', manifest), null); // (past ten: silent until "eleven" is a line)
});
