// 🛸 The tab's half of the agent lane (agent-flight.mjs): connect, run, fit, release.
import assert from 'node:assert/strict';
import test from 'node:test';
import { createAgentFlight, fitAnswer, ANSWER_BYTES } from '../agent-flight.mjs';

const flight = () => {
  const sent = [], calls = [];
  const api = {
    state: () => ({ room: 'plaza', nearby: Array.from({ length: 400 }, (_, i) => ({ name: `thing ${i}`, distance: i })) }),
    walkTo: async (to) => { calls.push(['walkTo', to]); return { ok: true, arrived: true }; },
    say: (text) => { calls.push(['say', text]); return { ok: true }; },
    stop: () => { calls.push(['stop']); return { ok: true }; },
    jump: () => { throw Error('no legs'); },
  };
  const f = createAgentFlight({ api, send: (m) => sent.push(m) });
  return { f, sent, calls };
};
const settle = () => new Promise((r) => setImmediate(r));

test('connecting needs no Enter and Escape releases the tab once', () => {
  const { f, sent, calls } = flight();
  assert.equal(f.flying(), false);
  assert.equal(f.hear({ type: 'agent-flying', name: 'aesel on test' }), true);
  assert.equal(f.flying(), true);
  for (const key of ['KeyW', 'Enter', 'NumpadEnter']) assert.equal(f.key(key), false);
  assert.deepEqual(sent, []);
  assert.equal(f.key('Escape'), true);
  assert.equal(f.flying(), false);
  assert.deepEqual(sent, [{ type: 'agent-release' }]);
  assert.deepEqual(calls, [['stop']]);
  assert.equal(f.key('Escape'), false);
});

test('a call runs on the surface and returns an answer', async () => {
  const { f, sent, calls } = flight();
  f.hear({ type: 'agent-flying', name: 'aesel' });
  f.hear({ type: 'agent-do', id: 'c1', verb: 'walkTo', args: ['trampoline'] });
  await settle();
  assert.deepEqual(calls.at(-1), ['walkTo', 'trampoline']);
  assert.deepEqual(sent.at(-1), { type: 'agent-done', id: 'c1', result: { ok: true, arrived: true } });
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
  f.hear({ type: 'agent-flying', name: 'a' });
  f.reset();
  assert.equal(f.flying(), false);
  assert.equal(calls.length, 2);
  assert.equal(f.hear({ type: 'welcome' }), false);
});

test('perf is a call the tab runs, and its answer fits the socket', async () => {
  const { VERBS } = await import('../agent-flight.mjs');
  assert.ok(VERBS.includes('perf'));
  const top = Array.from({ length: 20 }, (_, i) => ({ name: `Class.method${i} file.mjs`, self: i, total: i, calls: i * 1000 }));
  const sent = [];
  const f = createAgentFlight({ api: { perf: async () => ({ ok: true, mode: 'probe', pace: { fps: 41.4 }, top }) }, send: (m) => sent.push(m), now: () => 0 });
  f.hear({ type: 'agent-flying', name: 'aesel on test' });
  f.hear({ type: 'agent-do', id: 'p1', verb: 'perf', args: [{ ms: 4000 }] });
  await settle();
  const done = sent.find((m) => m.type === 'agent-done' && m.id === 'p1');
  assert.equal(done.result.ok, true);
  assert.equal(done.result.pace.fps, 41.4);
  assert.ok(JSON.stringify(done.result).length <= ANSWER_BYTES);
});

test('the guide distinguishes idle polling, active asks, quick actions and concurrent calls', async () => {
  let at = 0, finish;
  const board = status => ({ asks: [{ status }] });
  const api = {
    state: () => ({}),
    jump: () => ({ok:true}),
    walkTo: () => new Promise(resolve => { finish = resolve; }),
  };
  const f = createAgentFlight({ api, send() {}, now: () => at });
  assert.equal(f.working(board('working')), false);
  f.hear({ type:'agent-flying' });
  f.hear({ type:'agent-do', verb:'state' });
  await settle();
  for (const status of ['queued','paused','approval','done','failed','stopped'])
    assert.equal(f.working(board(status)),false,status);
  for (const status of ['working','retrying']) assert.equal(f.working(board(status)),true,status);
  f.hear({ type:'agent-do', verb:'jump' });
  await settle();
  assert.equal(f.working(),true);
  at = 500;
  assert.equal(f.working(),false);
  f.hear({ type:'agent-do', verb:'walkTo' });
  f.hear({ type:'agent-do', verb:'jump' });
  await settle();
  at = 2000;
  assert.equal(f.working(),true);
  finish({ok:true});
  await settle();
  assert.equal(f.working(),false);
  f.hear({ type:'agent-do', verb:'walkTo' });
  f.reset();
  f.hear({ type:'agent-flying' });
  assert.equal(f.working(),false);
  finish({ok:true});
  await settle();
});

test('frame measurements do not animate the guide and stop on cancellation or release', async () => {
  const sent = [], signals = [];
  const api = { perf: (_, signal) => new Promise(resolve => {
    signals.push(signal);
    signal.addEventListener('abort', () => resolve({ok:false}));
  }) };
  const f = createAgentFlight({api, send: m => sent.push(m), now: () => 123});
  f.hear({type:'agent-flying'});
  for (const id of ['one', 'two']) f.hear({type:'agent-do', id, verb:'perf', args:[{sampleMs:1000}]});
  assert.equal(f.working(), false);
  f.hear({type:'agent-cancel', id:'two'});
  assert.deepEqual(signals.map(s => s.aborted), [false, true]);
  f.hear({type:'agent-gone'});
  await Promise.resolve();
  assert.deepEqual(signals.map(s => s.aborted), [true, true]);
  assert.deepEqual(sent, []);
});
