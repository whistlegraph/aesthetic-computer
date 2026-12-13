// 🛸 The agent lane (agent-lane.mjs): who may fly whose tab, and what passes.
import assert from 'node:assert/strict';
import test from 'node:test';
import { EventEmitter } from 'node:events';
import { AgentLane, LANE_LIMITS } from '../agent-lane.mjs';

class Socket extends EventEmitter {
  constructor() { super(); this.readyState = 1; this.sent = []; this.closed = null; }
  send(value) { this.sent.push(JSON.parse(value)); }
  close(code, reason) { if (this.readyState === 3) return; this.readyState = 3; this.closed = { code, reason }; this.emit('close'); }
  say(message) { this.emit('message', Buffer.from(JSON.stringify(message))); }
  last(type) { return [...this.sent].reverse().find((m) => !type || m.type === type); }
}

// Tokens "a" and "a2" are @amy's, "b" is @bo's; anything else is no one's.
const ACCOUNTS = { a: { sub: 'auth0|A', handle: 'amy' }, a2: { sub: 'auth0|A', handle: 'amy' }, b: { sub: 'auth0|B', handle: 'bo' } };
function setup() {
  const timers = [];
  const tabs = []; // { ws, sub, handle }
  const told = new Map(); // tab socket → what the lane sent it
  const lane = new AgentLane({
    verify: async (token) => ACCOUNTS[token] || null,
    tabsOf: (sub) => tabs.filter((t) => t.sub === sub && t.ws.readyState === 1),
    sendTab: (ws, data) => { if (!told.has(ws)) told.set(ws, []); told.get(ws).push(data); },
    timers: {
      setTimeout: (fn, ms) => { const t = { fn, ms, live: true }; timers.push(t); return t; },
      clearTimeout: (t) => { if (t) t.live = false; },
    },
  });
  const tab = (sub, handle) => { const t = { ws: new Socket(), sub, handle }; tabs.push(t); return t.ws; };
  const fire = (ms) => timers.filter((t) => t.live && t.ms === ms).forEach((t) => { t.live = false; t.fn(); });
  const to = (ws) => told.get(ws) || [];
  return { lane, tab, fire, to };
}
const tick = () => new Promise((r) => setImmediate(r));
async function hello(lane, token, name = 'Aesel on test') {
  const agent = new Socket();
  lane.attach(agent);
  agent.say({ type: 'lane:hello', token, name });
  await tick();
  return agent;
}

test('the token waits for the welcome, and a hello must come', async () => {
  const { lane, fire } = setup();
  const agent = new Socket();
  lane.attach(agent);
  assert.equal(agent.sent[0].type, 'lane:welcome');
  fire(LANE_LIMITS.HELLO_MS);
  assert.equal(agent.closed.code, 4408);
});

test('a token nobody stands behind is refused, and nothing is asked', async () => {
  const { lane, tab, to } = setup();
  const mine = tab('auth0|A', 'amy');
  const agent = await hello(lane, 'stolen');
  assert.equal(agent.closed.code, 4401);
  assert.equal(to(mine).length, 0);
});

test("an agent asks only its own account's tabs, and flies the one that says yes", async () => {
  const { lane, tab, to } = setup();
  const one = tab('auth0|A', 'amy'), two = tab('auth0|A', 'amy'), bos = tab('auth0|B', 'bo');
  const agent = await hello(lane, 'a');
  assert.equal(to(bos).length, 0, "another person's tab is never asked");
  const asks = [to(one)[0], to(two)[0]];
  assert.deepEqual(asks.map((a) => a.type), ['agent-ask', 'agent-ask']);
  assert.equal(asks[0].name, 'Aesel on test');
  assert.equal(agent.last().type, 'lane:asking');
  // An answer from the wrong tab, or to an ask it was not given, does nothing.
  lane.hearTab(bos, { type: 'agent-answer', ask: asks[0].ask, yes: true });
  lane.hearTab(two, { type: 'agent-answer', ask: asks[0].ask, yes: true });
  assert.equal(agent.last().type, 'lane:asking');
  assert.equal(lane.hearTab(one, { type: 'agent-answer', ask: asks[0].ask, yes: true }), true);
  assert.deepEqual(agent.last(), { type: 'lane:flying', handle: 'amy' });
  assert.deepEqual(to(one).at(-1), { type: 'agent-flying', name: 'Aesel on test' }, 'the tab hears the yes was taken');
  assert.deepEqual(to(two).at(-1), { type: 'agent-ask-over', ask: asks[1].ask }, 'the other tab is told the ask is over');
});

test('a call passes to the tab and its answer comes back under the agent’s id', async () => {
  const { lane, tab, to } = setup();
  const mine = tab('auth0|A', 'amy');
  const agent = await hello(lane, 'a');
  lane.hearTab(mine, { type: 'agent-answer', ask: to(mine)[0].ask, yes: true });
  agent.say({ type: 'lane:do', id: 7, verb: 'walkTo', args: ['trampoline'] });
  await tick();
  const asked = to(mine).at(-1);
  assert.equal(asked.type, 'agent-do');
  assert.equal(asked.verb, 'walkTo');
  assert.deepEqual(asked.args, ['trampoline']);
  assert.notEqual(asked.id, 7, 'the tab sees the lane’s own id, not the agent’s');
  lane.hearTab(mine, { type: 'agent-done', id: asked.id, result: { ok: true, arrived: true } });
  assert.deepEqual(agent.last(), { type: 'lane:done', id: 7, result: { ok: true, arrived: true } });
});

test('only the surface’s own calls pass, and nothing before a yes', async () => {
  const { lane, tab, to } = setup();
  const mine = tab('auth0|A', 'amy');
  const agent = await hello(lane, 'a');
  agent.say({ type: 'lane:do', id: 1, verb: 'state' });
  await tick();
  assert.deepEqual(agent.last(), { type: 'lane:done', id: 1, result: { ok: false, error: 'not flying yet' } });
  lane.hearTab(mine, { type: 'agent-answer', ask: to(mine)[0].ask, yes: true });
  for (const verb of ['eval', 'constructor', '__proto__', 'help']) {
    agent.say({ type: 'lane:do', id: verb, verb });
    await tick();
    assert.equal(agent.last().result.ok, false, verb);
  }
  agent.say({ type: 'lane:do', id: 2, verb: 'say', args: ['a', 'b', 'c'] });
  await tick();
  assert.equal(agent.last().result.error, 'args is a list of at most two');
  assert.equal(to(mine).filter((m) => m.type === 'agent-do').length, 0);
});

test('no from the tab ends the lane; so does the tab taking the stick back, or closing', async () => {
  {
    const { lane, tab, to } = setup();
    const mine = tab('auth0|A', 'amy');
    const agent = await hello(lane, 'a');
    lane.hearTab(mine, { type: 'agent-answer', ask: to(mine)[0].ask, yes: false });
    assert.equal(agent.closed.code, 4403);
    assert.equal(agent.last().reason, 'the tab said no');
  }
  {
    const { lane, tab, to } = setup();
    const mine = tab('auth0|A', 'amy');
    const agent = await hello(lane, 'a');
    lane.hearTab(mine, { type: 'agent-answer', ask: to(mine)[0].ask, yes: true });
    lane.hearTab(mine, { type: 'agent-release' });
    assert.equal(agent.last().reason, 'the tab took the stick back');
    assert.equal(to(mine).at(-1).type, 'agent-gone');
  }
  {
    const { lane, tab, to } = setup();
    const mine = tab('auth0|A', 'amy');
    const agent = await hello(lane, 'a');
    lane.hearTab(mine, { type: 'agent-answer', ask: to(mine)[0].ask, yes: true });
    lane.tabGone(mine);
    assert.equal(agent.last().reason, 'the tab closed');
    assert.equal(lane.status().lanes, 0);
  }
});

test('the agent leaving lets the tab go', async () => {
  const { lane, tab, to } = setup();
  const mine = tab('auth0|A', 'amy');
  const agent = await hello(lane, 'a');
  lane.hearTab(mine, { type: 'agent-answer', ask: to(mine)[0].ask, yes: true });
  agent.close(1000, 'bye');
  assert.deepEqual(to(mine).at(-1), { type: 'agent-gone', reason: 'the agent left' });
  // A second agent may now ask the same tab.
  const again = await hello(lane, 'a2');
  assert.equal(to(mine).at(-1).type, 'agent-ask');
  assert.equal(again.last().type, 'lane:asking');
});

test('with no tab open it waits, and a tab opened later is asked', async () => {
  const { lane, tab, fire, to } = setup();
  const agent = await hello(lane, 'a');
  assert.deepEqual(agent.last(), { type: 'lane:waiting', handle: 'amy' });
  const later = tab('auth0|A', 'amy');
  fire(LANE_LIMITS.FIND_EVERY_MS);
  assert.equal(to(later)[0].type, 'agent-ask');
  assert.equal(agent.last().type, 'lane:asking');
});

test('a tab answers too much, or not at all', async () => {
  const { lane, tab, fire, to } = setup();
  const mine = tab('auth0|A', 'amy');
  const agent = await hello(lane, 'a');
  lane.hearTab(mine, { type: 'agent-answer', ask: to(mine)[0].ask, yes: true });
  agent.say({ type: 'lane:do', id: 'a', verb: 'state' });
  await tick();
  lane.hearTab(mine, { type: 'agent-done', id: to(mine).at(-1).id, result: { text: 'x'.repeat(LANE_LIMITS.MAX_RESULT_BYTES) } });
  assert.deepEqual(agent.last().result, { ok: false, error: 'the answer was too long' });
  agent.say({ type: 'lane:do', id: 'b', verb: 'jump' });
  await tick();
  fire(LANE_LIMITS.DO_MS);
  assert.deepEqual(agent.last(), { type: 'lane:done', id: 'b', result: { ok: false, error: 'the tab did not answer' } });
});

test('one account keeps at most two agents, and a tab is flown by one at a time', async () => {
  const { lane, tab, to } = setup();
  const mine = tab('auth0|A', 'amy');
  const first = await hello(lane, 'a');
  lane.hearTab(mine, { type: 'agent-answer', ask: to(mine)[0].ask, yes: true });
  const second = await hello(lane, 'a2');
  assert.equal(to(mine).filter((m) => m.type === 'agent-ask').length, 1, 'a flown tab is not asked again');
  assert.deepEqual(second.last(), { type: 'lane:waiting', handle: 'amy' });
  const third = await hello(lane, 'a');
  assert.equal(third.closed.code, 4429);
  assert.equal(first.last().type, 'lane:flying');
});

// 🔎 A guest drone, by name: the keeper's agent alone, read only, with no ⏎.
function guestSetup() {
  const timers = [];
  const guests = []; // { ws, drone }
  const told = new Map();
  const lane = new AgentLane({
    verify: async (token) => ACCOUNTS[token] || null,
    tabsOf: () => [],
    guestsOf: (drone) => guests.filter((g) => g.drone === drone && g.ws.readyState === 1),
    keeps: (handle) => handle === 'amy',
    sendTab: (ws, data) => { if (!told.has(ws)) told.set(ws, []); told.get(ws).push(data); },
    timers: {
      setTimeout: (fn, ms) => { const t = { fn, ms, live: true }; timers.push(t); return t; },
      clearTimeout: (t) => { if (t) t.live = false; },
    },
  });
  const guest = (drone) => { const g = { ws: new Socket(), drone }; guests.push(g); return g.ws; };
  const fire = (ms) => timers.filter((t) => t.live && t.ms === ms).forEach((t) => { t.live = false; t.fn(); });
  const dial = async (token, drone) => {
    const agent = new Socket();
    lane.attach(agent);
    agent.say({ type: 'lane:hello', token, name: 'claude', drone });
    await tick();
    return agent;
  };
  return { lane, guest, fire, dial, to: (ws) => told.get(ws) || [] };
}

test('the keeper reads a guest drone by its name at once; nobody else may', async () => {
  const { guest, dial, to } = guestSetup();
  const fixa = guest('fixa');
  const other = guest('vemi');
  const bo = await dial('b', 'fixa');
  assert.equal(bo.closed.code, 4403);
  assert.equal(to(fixa).length, 0);
  const amy = await dial('a', 'Fixa');
  assert.deepEqual(amy.last('lane:flying'), { type: 'lane:flying', handle: 'amy', drone: 'fixa' });
  assert.deepEqual(to(fixa), [{ type: 'agent-flying', name: 'claude' }]);
  assert.equal(to(other).length, 0);
  assert.equal((await dial('a', 'not a name!')).closed.code, 4400);
});

test('a guest drone is read only, and its screen can still let go', async () => {
  const { lane, guest, dial, to } = guestSetup();
  const fixa = guest('fixa');
  const amy = await dial('a', 'fixa');
  amy.say({ type: 'lane:do', id: 1, verb: 'say', args: ['hi'] });
  assert.match(amy.last('lane:done').result.error, /read only/);
  assert.equal(to(fixa).filter((m) => m.type === 'agent-do').length, 0);
  amy.say({ type: 'lane:do', id: 2, verb: 'perf', args: [{}] });
  const asked = to(fixa).find((m) => m.type === 'agent-do');
  assert.equal(asked.verb, 'perf');
  lane.hearTab(fixa, { type: 'agent-done', id: asked.id, result: { ok: true, fps: 60 } });
  assert.deepEqual(amy.last('lane:done'), { type: 'lane:done', id: 2, result: { ok: true, fps: 60 } });
  lane.hearTab(fixa, { type: 'agent-release' });
  assert.equal(amy.last('lane:ended').reason, 'the tab took the stick back');
});

test('a guest drone not there yet is waited for', async () => {
  const { guest, dial, fire } = guestSetup();
  const amy = await dial('a', 'fixa');
  assert.deepEqual(amy.last(), { type: 'lane:waiting', handle: 'amy', drone: 'fixa' });
  guest('fixa');
  fire(LANE_LIMITS.FIND_EVERY_MS);
  assert.equal(amy.last().type, 'lane:flying');
});
