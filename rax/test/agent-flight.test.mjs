// 🛸 The tab's half of the agent lane (agent-flight.mjs): ask, answer, run, fit.
import assert from 'node:assert/strict';
import test from 'node:test';
import { createAgentFlight, fitAnswer, callWords, ANSWER_BYTES } from '../agent-flight.mjs';

const flight = () => {
  const sent = [], calls = [];
  let t = 0;
  const api = {
    state: () => ({ room: 'plaza', nearby: Array.from({ length: 400 }, (_, i) => ({ name: `thing ${i}`, distance: i })) }),
    walkTo: async (to) => { calls.push(['walkTo', to]); return { ok: true, arrived: true }; },
    say: (text) => { calls.push(['say', text]); return { ok: true }; },
    stop: () => { calls.push(['stop']); return { ok: true }; },
    jump: () => { throw Error('no legs'); },
  };
  const f = createAgentFlight({ api, send: (m) => sent.push(m), now: () => t });
  return { f, sent, calls, at: (ms) => { t = ms; } };
};
const settle = () => new Promise((r) => setImmediate(r));

test('an ask shows on the plate; enter lets it, and flying waits for the server', () => {
  const { f, sent } = flight();
  assert.equal(f.hear({ type: 'agent-ask', ask: 'k1', name: 'aesel on test' }), true);
  assert.deepEqual(f.plate(), { kind: 'ask', name: 'aesel on test' });
  assert.equal(f.key('KeyW'), false, 'other keys pass');
  assert.equal(f.key('Enter'), true);
  assert.deepEqual(sent.at(-1), { type: 'agent-answer', ask: 'k1', yes: true });
  assert.equal(f.flying(), false);
  f.hear({ type: 'agent-flying', name: 'aesel on test' });
  assert.equal(f.flying(), true);
});

test('escape says no to an ask, and takes the stick back from a flight', () => {
  const { f, sent, calls } = flight();
  f.hear({ type: 'agent-ask', ask: 'k1', name: 'a' });
  f.key('Escape');
  assert.deepEqual(sent.at(-1), { type: 'agent-answer', ask: 'k1', yes: false });
  assert.equal(f.plate(), null);
  f.hear({ type: 'agent-flying', name: 'a' });
  assert.equal(f.key('Escape'), true);
  assert.deepEqual(sent.at(-1), { type: 'agent-release' });
  assert.deepEqual(calls.at(-1), ['stop']);
  assert.equal(f.key('Escape'), false, 'then escape is the page’s own again');
});

test('a call runs on the surface and its answer goes back; the plate says what it did for a while', async () => {
  const { f, sent, calls, at } = flight();
  f.hear({ type: 'agent-flying', name: 'aesel' });
  f.hear({ type: 'agent-do', id: 'c1', verb: 'walkTo', args: ['trampoline'] });
  await settle();
  assert.deepEqual(calls.at(-1), ['walkTo', 'trampoline']);
  assert.deepEqual(sent.at(-1), { type: 'agent-done', id: 'c1', result: { ok: true, arrived: true } });
  assert.deepEqual(f.plate(), { kind: 'flying', name: 'aesel', last: 'walks to trampoline' });
  at(10000);
  assert.deepEqual(f.plate(), { kind: 'flying', name: 'aesel', last: null }, 'flying, the plate stays: whose hands, and esc');
  f.hear({ type: 'agent-do', id: 'c3', verb: 'state' });
  await settle();
  assert.equal(f.plate().last, null, 'a cockpit reading state is not news');
  f.hear({ type: 'agent-do', id: 'c2', verb: 'jump' });
  await settle();
  assert.deepEqual(sent.at(-1).result, { ok: false, error: 'no legs' });
});

test('nothing runs unless flying, and only the surface’s calls', async () => {
  const { f, sent, calls } = flight();
  f.hear({ type: 'agent-do', id: 'c1', verb: 'say', args: ['hi'] });
  await settle();
  assert.equal(sent.at(-1).result.error, 'not flying');
  f.hear({ type: 'agent-flying', name: 'a' });
  for (const verb of ['constructor', 'toString', 'help', 'drive']) {
    f.hear({ type: 'agent-do', id: verb, verb });
    await settle();
    assert.equal(sent.at(-1).result.ok, false, verb);
  }
  assert.equal(calls.length, 0);
});

test('a long answer is cut to fit, nearest things kept', async () => {
  const { f, sent } = flight();
  f.hear({ type: 'agent-flying', name: 'a' });
  f.hear({ type: 'agent-do', id: 'c', verb: 'state' });
  await settle();
  const { result } = sent.at(-1);
  assert.ok(new TextEncoder().encode(JSON.stringify(result)).length <= ANSWER_BYTES);
  assert.equal(result.cut, true);
  assert.equal(result.nearby[0].name, 'thing 0');
  assert.equal(result.room, 'plaza');
  assert.ok(fitAnswer('x'.repeat(20000)).length < ANSWER_BYTES);
});

test('the agent leaving stops the drone; a lost socket forgets the lane', () => {
  const { f, calls } = flight();
  f.hear({ type: 'agent-flying', name: 'a' });
  f.hear({ type: 'agent-gone', reason: 'the agent left' });
  assert.deepEqual(calls.at(-1), ['stop']);
  assert.equal(f.flying(), false);
  f.hear({ type: 'agent-ask', ask: 'k2', name: 'a' });
  f.reset();
  assert.equal(f.plate(), null);
  assert.equal(f.hear({ type: 'welcome' }), false);
  assert.equal(callWords('look', [{ yaw: 90.4 }]), 'looks 90°');
});

test('perf is a call the tab runs, and its answer fits the socket', async () => {
  const { VERBS } = await import('../agent-flight.mjs');
  assert.ok(VERBS.includes('perf'));
  const top = Array.from({ length: 20 }, (_, i) => ({ name: `Class.method${i} file.mjs`, self: i, total: i, calls: i * 1000 }));
  const sent = [];
  const f = createAgentFlight({ api: { perf: async () => ({ ok: true, mode: 'probe', pace: { fps: 41.4 }, top }) }, send: (m) => sent.push(m), now: () => 0 });
  f.hear({ type: 'agent-ask', ask: 'k1', name: 'aesel on test' });
  f.key('Enter');
  f.hear({ type: 'agent-flying', name: 'aesel on test' });
  f.hear({ type: 'agent-do', id: 'p1', verb: 'perf', args: [{ ms: 4000 }] });
  await settle();
  const done = sent.find((m) => m.type === 'agent-done' && m.id === 'p1');
  assert.equal(done.result.ok, true);
  assert.equal(done.result.pace.fps, 41.4);
  assert.ok(JSON.stringify(done.result).length <= ANSWER_BYTES);
});
