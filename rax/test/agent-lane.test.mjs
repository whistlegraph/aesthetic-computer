// 🛸 The agent lane (agent-lane.mjs): who may fly whose tab, and what passes.
import assert from 'node:assert/strict';
import test from 'node:test';
import { EventEmitter } from 'node:events';
import { mkdtemp, readFile, rm, stat } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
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

test('one verified tab connects silently and other tabs cannot answer its calls', async () => {
  const { lane, tab, to } = setup();
  const bos = tab('auth0|B', 'bo'), one = tab('auth0|A', 'amy'), two = tab('auth0|A', 'amy');
  const agent = await hello(lane, 'a');
  assert.deepEqual(to(bos), []);
  assert.deepEqual(to(two), []);
  assert.deepEqual(to(one), [{ type: 'agent-flying', name: 'Aesel on test' }]);
  assert.deepEqual(agent.sent.map(m => m.type), ['lane:welcome', 'lane:flying']);
  agent.say({ type: 'lane:do', id: 7, verb: 'state' });
  const id = to(one).at(-1).id;
  for (const other of [two, bos]) {
    lane.hearTab(other, { type: 'agent-done', id, result: 'wrong' });
    lane.hearTab(other, { type: 'agent-release' });
    assert.equal(agent.last().type, 'lane:flying');
  }
  lane.hearTab(one, { type: 'agent-done', id, result: 'right' });
  assert.equal(agent.last().result, 'right');
  const second = await hello(lane, 'a2');
  assert.equal(second.last().type, 'lane:flying');
  assert.equal(to(two)[0].type, 'agent-flying');
});

test('a call passes to the tab and its answer comes back under the agent’s id', async () => {
  const { lane, tab, to } = setup();
  const mine = tab('auth0|A', 'amy');
  const agent = await hello(lane, 'a');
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

test('only surface calls pass, and only once a tab connects', async () => {
  const { lane, tab, to, fire } = setup();
  const agent = await hello(lane, 'a');
  agent.say({ type: 'lane:do', id: 1, verb: 'state' });
  await tick();
  assert.deepEqual(agent.last(), { type: 'lane:done', id: 1, result: { ok: false, error: 'not flying yet' } });
  const mine = tab('auth0|A', 'amy');
  fire(LANE_LIMITS.FIND_EVERY_MS);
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

test('the tab can release the agent or close the connection', async () => {
  {
    const { lane, tab, to } = setup();
    const mine = tab('auth0|A', 'amy');
    const agent = await hello(lane, 'a');
    lane.hearTab(mine, { type: 'agent-release' });
    assert.equal(agent.last().reason, 'the tab took the stick back');
    assert.equal(to(mine).at(-1).type, 'agent-gone');
  }
  {
    const { lane, tab, to } = setup();
    const mine = tab('auth0|A', 'amy');
    const agent = await hello(lane, 'a');
    lane.tabGone(mine);
    assert.equal(agent.last().reason, 'the tab closed');
    assert.equal(lane.status().lanes, 0);
  }
});

test('the agent leaving lets the tab go', async () => {
  const { lane, tab, to } = setup();
  const mine = tab('auth0|A', 'amy');
  const agent = await hello(lane, 'a');
  agent.close(1000, 'bye');
  assert.deepEqual(to(mine).at(-1), { type: 'agent-gone', reason: 'the agent left' });
  // A second agent may now use the same tab.
  const again = await hello(lane, 'a2');
  assert.equal(to(mine).at(-1).type, 'agent-flying');
  assert.equal(again.last().type, 'lane:flying');
});

test('with no tab open it waits, and a tab opened later connects', async () => {
  const { lane, tab, fire, to } = setup();
  const agent = await hello(lane, 'a');
  assert.deepEqual(agent.last(), { type: 'lane:waiting', handle: 'amy' });
  const later = tab('auth0|A', 'amy');
  fire(LANE_LIMITS.FIND_EVERY_MS);
  assert.equal(to(later)[0].type, 'agent-flying');
  assert.equal(agent.last().type, 'lane:flying');
});

test('a tab answers too much, or not at all', async () => {
  const { lane, tab, fire, to } = setup();
  const mine = tab('auth0|A', 'amy');
  const agent = await hello(lane, 'a');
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
  const second = await hello(lane, 'a2');
  assert.equal(to(mine).filter((m) => m.type === 'agent-flying').length, 1, 'a connected tab stays with its first agent');
  assert.deepEqual(second.last(), { type: 'lane:waiting', handle: 'amy' });
  const third = await hello(lane, 'a');
  assert.equal(third.closed.code, 4429);
  assert.equal(first.last().type, 'lane:flying');
});

// 🔎 A guest drone, by name: the keeper's agent alone, read only, with no ⏎.
function guestSetup(stateDir) {
  const timers = [];
  const guests = []; // { ws, drone }
  const told = new Map();
  const lane = new AgentLane({
    stateDir,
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

test('only the verified keeper can deliver an addressed ask to one session', async () => {
  const { lane, to, fire } = guestSetup();
  const subscribe = async token => {
    const agent = new Socket();
    lane.attach(agent);
    agent.say({ type: 'lane:missions', token });
    await tick();
    return agent;
  };
  assert.equal((await subscribe('b')).closed.code, 4403);
  const watcher = await subscribe('a');
  assert.equal(watcher.last().type, 'lane:listening');
  assert.equal((await subscribe('a2')).closed.code, 4409);
  const ws = new Socket();
  const member = { ws, signedIn: true, handle: 'amy', accountId: ACCOUNTS.a.sub };
  const request = 'aesel check the frame rate';
  assert.equal(lane.mission({ ...member, signedIn: false }, request), false);
  assert.equal(lane.mission({ ...member, accountId: ACCOUNTS.b.sub }, request), true);
  assert.match(to(ws).at(-1).text, /Loop off/);
  assert.equal(lane.mission(member, 'hello aesel'), false);
  assert.equal(lane.mission(member, 'aesel status'), true);
  assert.equal(watcher.last().type, 'lane:listening');
  assert.equal(lane.mission(member, request), true);
  const ask = watcher.last();
  assert.equal(ask.task, 'check the frame rate');
  watcher.say({ type: 'lane:ack', id: ask.id, ok: true });
  assert.equal(to(ws).at(-1).text, 'Ask ' + ask.id.slice(0, 6) + ' queued');
  assert.equal(lane.mission(member, request), true);
  fire(8000);
  assert.match(to(ws).at(-1).text, /delivery unknown/);
  assert.equal(lane.mission(member, 'aesel stop'), true);
  assert.equal(lane.mission(member, request), true);
  assert.match(to(ws).at(-1).text, /Loop off/);
  assert.equal(watcher.closed.code, 1000);
});

test('queue titles survive listener and server restarts for the same verified account and full ID', async t => {
  const stateDir = await mkdtemp(join(tmpdir(), 'rax-titles-'));
  t.after(() => rm(stateDir, { recursive:true, force:true }));
  let { lane, to } = guestSetup(stateDir);
  const member = { ws: new Socket(), signedIn: true, handle: 'amy', accountId: ACCOUNTS.a.sub };
  async function listen() {
    const watcher = new Socket();
    lane.attach(watcher);
    watcher.say({ type: 'lane:missions', token: 'a' });
    await tick();
    return watcher;
  }
  const watcher = await listen();
  function request(task, ok = true) {
    lane.mission(member, 'aesel ' + task);
    const { id } = watcher.last();
    watcher.say({ type: 'lane:ack', id, ok });
    return 'rax-' + id;
  }
  const first = request('Could we please show   summaries in the queue?');
  const second = request('fix the alignment of the top right text on phones with a display cutout');
  const rejected = request('do not display', false);
  const collision = first.slice(0, -1) + (first.endsWith('0') ? '1' : '0');
  function update(socket) {
    socket.say({ type: 'lane:tickets', agent: 'codex', machine: 'desk', waiting: 1,
      tickets: [second, first, collision, rejected].map((id, i) => ({
        id, status: i ? 'done' : 'working', summary: 'spoofed',
      })) });
    lane.syncBoard(member);
    return to(member.ws).at(-1).board.asks.map(t => t.summary);
  }
  const titles = update(watcher);
  assert.match(titles[0], /^fix the alignment.*\.\.\.$/);
  assert(titles[0].length <= 48);
  assert.deepEqual(titles.slice(1), ['show summaries in the queue', undefined, undefined]);
  watcher.close();
  const next = await listen();
  assert.deepEqual(update(next), titles);
  next.close();
  await lane.saved;
  const file = join(stateDir, 'ask-titles.json');
  const saved = await readFile(file, 'utf8');
  assert.equal((await stat(file)).mode & 0o077, 0);
  assert.equal(JSON.parse(saved).length, 2);
  for (const text of [member.accountId, first.slice(4), 'Could we', 'display cutout', 'do not display', 'spoofed'])
    assert.ok(!saved.includes(text));
  ({ lane, to } = guestSetup(stateDir));
  const restarted = await listen();
  assert.deepEqual(update(restarted), titles);
  restarted.close();
  // Even if the keeper handle transfers, old titles belong to the original account.
  lane.verify = async () => ({ sub:ACCOUNTS.b.sub, handle:member.handle });
  member.accountId = ACCOUNTS.b.sub;
  assert(update(await listen()).every(title => title === undefined));
});

test('cancel identifies only a sample on the caller’s own lane', async () => {
  const { lane, tab, to } = setup();
  const mine = tab('auth0|A', 'amy');
  tab('auth0|B', 'bo');
  const agent = await hello(lane, 'a'), other = await hello(lane, 'b');
  agent.say({type:'lane:do', id:7, verb:'perf', args:[{ms:0,sampleMs:1000}]});
  const asked = to(mine).at(-1);
  other.say({type:'lane:cancel', id:7});
  assert.equal(to(mine).at(-1), asked);
  assert.equal(lane.status().calls, 1);
  agent.say({type:'lane:cancel', id:7});
  assert.deepEqual(to(mine).at(-1), {type:'agent-cancel',id:asked.id});
  assert.equal(lane.status().calls, 0);
  lane.hearTab(mine,{type:'agent-done',id:asked.id,result:'late'});
  assert.equal(agent.last().type, 'lane:flying');
});
