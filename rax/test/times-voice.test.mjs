import { test } from 'node:test';
import assert from 'node:assert/strict';
import { existsSync, readFileSync } from 'node:fs';
import { back, COURT, FLIGHT, flight, fresh, land } from '../times.mjs';
import { HZ } from '../world.mjs';
import { towerAnnouncer, productClips, rightCalls, NEXT_LEAD } from '../times-voice.mjs';
import { plan } from '../voice.mjs';

const { clips } = JSON.parse(readFileSync(new URL('../voice/manifest.json', import.meta.url)));
const duration = (ids, lead) => plan(ids.map(id => ({ id, ...clips[id] })), { now: 0, when: 'now', lead }).at(-1).end / 1000;
const words = ids => ids.map(id => clips[id].text).join(' ');
const question = t => t.ask.line.split('×').map(id => clips[id].text).join(' times ');
const product = n => 'the answer is ' + words(productClips(n));
const rig = (load = async () => ({ clips })) => {
  const calls = [];
  let stops = 0;
  const tell = towerAnnouncer({
    load, drop() { stops++; }, warm() {},
    say(ids, { said }) { calls.push(ids); said?.(); },
  });
  return { calls, tell, stops: () => stops };
};

test('each question fits the shortest flight and each correction fits the trip to the shop', async () => {
  const { tell, calls } = rig();
  for (let a = 1; a <= COURT.floors; a++) for (let b = 1; b <= 12; b++) {
    const n = a * b;
    tell({ seed: 0, turn: a * 100 + b, ask: { line: a + '×' + b, n } });
    await Promise.resolve();
    const question = calls.at(-1), answer = productClips(n);
    assert.deepEqual(question, [String(a), 'times', String(b)]);
    for (const id of [...question, ...answer]) assert.ok(clips[id], 'recording for ' + id);
    assert.equal(answer.reduce((sum, part) => sum + Number(part), 0), n);
    assert.ok(duration(question) < flight(FLIGHT.first, COURT.rise));
    assert.ok(duration(['the-answer-is', ...answer]) < FLIGHT.out);
  }
  assert.deepEqual(productClips(12), ['12']);
  assert.deepEqual(productClips(42), ['40', '2']);
  assert.deepEqual(productClips(100), ['100']);
  assert.deepEqual(productClips(108), ['100', '8']);
  assert.deepEqual(productClips(144), ['100', '40', '4']);
});

test('every product and following question fit between landings, including a half-compressed start', () => {
  const pairs = Array.from({ length: 144 }, (_, i) => [1 + Math.floor(i / 12), 1 + i % 12]);
  const available = FLIGHT.press / (2 * HZ) + flight(FLIGHT.first, COURT.rise);
  for (const [key, c] of Object.entries(clips)) if (key.startsWith('quick-')) {
    assert.ok(existsSync(new URL('../voice/' + c.file, import.meta.url)), c.file);
    assert.ok(c.dur > 0 && c.dur < clips[key.slice(6)].dur);
  }
  for (const [a, b] of pairs) for (const [x, y] of pairs) {
    const ask = [String(x), 'times', String(y)];
    const [result, next] = rightCalls(a * b, ask, clips);
    assert.equal(words(result), product(a * b));
    assert.equal(words(next), words(ask));
    assert.ok(duration(result) + duration(next, NEXT_LEAD) + .005 < available);
  }
});

test('one welcome, each product once, then the next or returning question', async () => {
  const { tell, calls, stops } = rig();
  const update = async t => { tell(t); await Promise.resolve(); return t; };
  let t = await update(fresh(8));
  t = await update(land(t, 0, 0));
  t = await update(land(t, 0, 0));
  assert.deepEqual(calls, [['times-tower']]);
  t = await update(land(t, 0, 1));
  t = await update(land(t, 1, 0));
  await update({ ...t });
  assert.equal(calls.length, 2, 'the same sum stays up across bounces');
  const solved = t.ask.n;
  t = await update(land(t, 1, t.ask.right));
  await update({ ...t });
  assert.equal(calls.length, 4);
  assert.deepEqual(calls.slice(-2).map(words), [product(solved), question(t)]);
  const missed = t.ask.n;
  t = await update(land(t, 2, t.ask.right === 1 ? 2 : 1));
  assert.deepEqual(calls.at(-1), ['the-answer-is', ...productClips(missed)]);
  await update(null);
  await update(null);
  assert.equal(stops(), 4, 'once per replacement and once on leaving');
  t = await update(back(t));
  const [left, right] = t.ask.line.split('×');
  assert.deepEqual(calls.at(-1), [left, 'times', right]);
  await update(land(t, t.n, 0));
  assert.equal(calls.length, 6, 'the free return bounce stays quiet');
  await update({ ...t, fall: 0, said: { kind: 'fell' } });
  assert.equal(stops(), 5);
  await update({ ...t, turn: t.turn + 1, n: 0, said: { kind: 'finish' } });
  assert.deepEqual(calls.at(-1), ['tower-top']);
});

test('leaving or changing the question while the manifest loads cancels the pending call', async () => {
  const { promise, resolve } = Promise.withResolvers();
  const { tell, calls } = rig(() => promise);
  tell(fresh(9));
  tell(null);
  const t = land(fresh(10), 0, 1);
  tell(t);
  const next = land(t, 1, t.ask.right);
  tell(next);
  resolve({ clips });
  await promise;
  await Promise.resolve();
  assert.deepEqual(calls.map(words), [product(t.ask.n), question(next)]);
});

test('the last pad gives the product before the celebration even though the turn stays the same', async () => {
  const { tell, calls } = rig();
  const top = { ...fresh(7), turn: 85, n: COURT.length, right: 71, ask: { line: '12×12', n: 144, right: 2 } };
  tell(top);
  await Promise.resolve();
  const win = land(top, top.n, 2);
  tell(win);
  await Promise.resolve();
  tell({ ...win, fall: 0 });
  await Promise.resolve();
  assert.deepEqual(calls.map(words), [question(top), product(144), 'You made it!']);
});

test('muting during the answer cancels the follow-up and unmuting cannot replay a success', async () => {
  const { tell, calls } = rig();
  const t = land(fresh(10), 0, 1);
  tell(t);
  await Promise.resolve();
  const next = land(t, 1, t.ask.right);
  tell(next);
  await Promise.resolve();
  tell(null);
  await Promise.resolve();
  assert.deepEqual(calls.map(words), [question(t), product(t.ask.n)]);
  tell(next);
  await Promise.resolve();
  assert.deepEqual(calls.map(words), [question(t), product(t.ask.n), question(next)]);
});
