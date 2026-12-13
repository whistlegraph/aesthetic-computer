// A native agent authenticates on /agent. The server connects it to one
// available tab of that same account. Esc releases the tab. The keeper can
// also inspect a guest drone by name, limited to READ_VERBS.
// The token travels in the first frame after welcome, never in the URL.
// Agent → server: lane:hello { token, name, drone? } · lane:do { id, verb, args } · lane:end
// Server → agent: lane:welcome · lane:waiting · lane:flying · lane:done { id, result } · lane:ended { reason }
// Server → tab:   agent-flying { name } · agent-do { id, verb, args } · agent-gone { reason }
// Tab → server:   agent-done { id, result } · agent-release

import { randomBytes } from 'node:crypto';

export const VERBS = Object.freeze(['state', 'describe', 'walkTo', 'look', 'move', 'stop', 'use', 'drop', 'jump', 'say', 'perf', 'stats']);
export const READ_VERBS = Object.freeze(['state', 'describe', 'perf', 'stats']); // (all a guest drone's lane may ask: three that change nothing, and that screen's own ` panel)
export const LANE_LIMITS = Object.freeze({
  HELLO_MS: 5000, // A socket that has not said hello by then is dropped.
  FIND_MS: 5 * 60 * 1000, // How long an agent waits for an available tab.
  FIND_EVERY_MS: 2000, // How often it looks again for a tab opened since.
  DO_MS: 45 * 1000, // One call (a walk is given 30 s, a held stick 20).
  IDLE_MS: 30 * 60 * 1000, // A lane nobody has used for this long ends.
  MAX_LANES: 64, // Over the whole server.
  MAX_PER_ACCOUNT: 2,
  MAX_IN_FLIGHT: 4,
  MAX_HELLO_BYTES: 8192,
  MAX_ASK_BYTES: 2048,
  MAX_RESULT_BYTES: 7000, // Under the /play socket's 8 KB frame.
});
const L = LANE_LIMITS;
const NAME = /^[\p{L}\p{N} ._'’@()-]{1,40}$/u;
const DRONE = /^[\p{L}\p{N}_-]{1,40}$/u;
const ID = (value) => (typeof value === 'string' && value.length <= 64) || (Number.isInteger(value) && value >= 0) ? value : null;
const bytes = (data) => (typeof data === 'string' ? Buffer.byteLength(data) : data?.length ?? 0);
const token = () => randomBytes(8).toString('hex');

function say(ws, type, content = {}) {
  if (ws?.readyState !== 1) return false;
  try { ws.send(JSON.stringify({ type, ...content })); return true; } catch { return false; }
}

export class AgentLane {
  // verify: async (token) → { sub, handle } for a token AC stands behind, else null.
  // tabsOf: (sub) → [{ ws, handle }], that account's open, signed-in tabs.
  // sendTab: (ws, data) → the server's own send to a tab.
  // guestsOf: (drone) → [{ ws }], the signed-out screens flying under that name (lower case).
  // keeps: (handle) → whether that handle is the keeper, who alone may read a guest.
  constructor({ verify, tabsOf, sendTab, guestsOf = () => [], keeps = () => false, timers = { setTimeout, clearTimeout } } = {}) {
    Object.assign(this, { verify, tabsOf, sendTab, guestsOf, keeps, timers });
    this.lanes = new Set();
    this.byTab = new Map(); // tab socket → the lane flying it
    this.doing = new Map(); // call id → { lane, id, timer }
  }

  // An agent's socket, already upgraded on /agent (the server refused a page).
  attach(ws) {
    if (this.lanes.size >= L.MAX_LANES) return this.refuse(ws, 4429, 'Busy');
    const lane = { ws, sub: null, handle: null, drone: null, name: 'an agent', state: 'hello', tab: null, told: false, timer: null, idle: null, until: 0 };
    this.lanes.add(lane);
    // Said first and waited for: an older server treats the socket as nothing and the token is never sent.
    say(ws, 'lane:welcome');
    lane.timer = this.timers.setTimeout(() => { if (lane.state === 'hello') this.end(lane, 'No hello', 4408); }, L.HELLO_MS);
    ws.on('message', (data) => void this.fromAgent(lane, data));
    const gone = () => this.end(lane, 'the agent left');
    ws.on('close', gone);
    ws.on('error', gone);
  }

  refuse(ws, code, reason) {
    say(ws, 'lane:ended', { reason });
    try { ws.close(code, reason); } catch {}
  }

  async fromAgent(lane, data) {
    let m = null;
    try { m = bytes(data) <= (lane.state === 'hello' ? L.MAX_HELLO_BYTES : L.MAX_ASK_BYTES) ? JSON.parse(data.toString()) : null; } catch {}
    if (!m || lane.state === 'gone') return;
    if (lane.state === 'hello') {
      if (m.type !== 'lane:hello' || typeof m.token !== 'string' || !m.token || m.token.length > 4096) return this.end(lane, 'Bad hello', 4400);
      lane.state = 'verifying';
      this.timers.clearTimeout(lane.timer);
      let who = null;
      try { who = await this.verify(m.token); } catch {}
      if (lane.state !== 'verifying') return; // (Left while the token was checked.)
      if (!who?.sub) return this.end(lane, 'Unauthorized', 4401);
      if (m.drone !== undefined) {
        if (typeof m.drone !== 'string' || !DRONE.test(m.drone)) return this.end(lane, 'Bad hello', 4400);
        if (!this.keeps(who.handle)) return this.end(lane, 'only the keeper reads a guest drone', 4403);
        lane.drone = m.drone.toLowerCase();
      }
      if ([...this.lanes].filter((l) => l.sub === who.sub && l.state !== 'gone').length >= L.MAX_PER_ACCOUNT) return this.end(lane, 'Too many agents', 4429);
      Object.assign(lane, { sub: who.sub, handle: who.handle || null, state: 'finding', until: Date.now() + L.FIND_MS });
      if (typeof m.name === 'string' && NAME.test(m.name)) lane.name = m.name;
      return this.find(lane);
    }
    if (m.type === 'lane:end') return this.end(lane, 'the agent ended it', 1000);
    if (m.type === 'lane:do') return this.call(lane, m);
  }

  find(lane) {
    if (lane.state !== 'finding') return;
    if (Date.now() > lane.until) {
      const reason = lane.drone ? `no guest drone called ${lane.drone}`
        : `no available rax tab signed in as ${lane.handle ? '@' + lane.handle : 'you'}`;
      return this.end(lane, reason, 4408);
    }
    let tabs = [];
    try { tabs = (lane.drone ? this.guestsOf(lane.drone) : this.tabsOf(lane.sub)) || []; } catch {}
    const tab = tabs.find(t => t.ws?.readyState === 1 && !this.byTab.has(t.ws));
    const target = { handle: lane.handle, ...(lane.drone ? { drone: lane.drone } : {}) };
    if (tab) {
      Object.assign(lane, { state: 'flying', tab: tab.ws });
      this.byTab.set(tab.ws, lane);
      this.touch(lane);
      this.sendTab(tab.ws, { type: 'agent-flying', name: lane.name });
      return void say(lane.ws, 'lane:flying', target);
    }
    if (!lane.told) {
      lane.told = true;
      say(lane.ws, 'lane:waiting', target);
    }
    lane.timer = this.timers.setTimeout(() => this.find(lane), L.FIND_EVERY_MS);
  }

  call(lane, m) {
    const id = ID(m.id);
    if (id === null) return;
    const fail = (error) => say(lane.ws, 'lane:done', { id, result: { ok: false, error } });
    if (lane.state !== 'flying') return fail('not flying yet');
    if (!VERBS.includes(m.verb)) return fail(`no such call: ${String(m.verb).slice(0, 24)}`);
    if (lane.drone && !READ_VERBS.includes(m.verb)) return fail('a guest drone is read only: state, describe, perf, stats');
    const args = m.args === undefined ? [] : m.args;
    if (!Array.isArray(args) || args.length > 2) return fail('args is a list of at most two');
    if ([...this.doing.values()].filter((d) => d.lane === lane).length >= L.MAX_IN_FLIGHT) return fail('too many calls at once');
    const key = token();
    const timer = this.timers.setTimeout(() => { if (this.doing.delete(key)) fail('the tab did not answer'); }, L.DO_MS);
    this.doing.set(key, { lane, id, timer });
    this.touch(lane);
    this.sendTab(lane.tab, { type: 'agent-do', id: key, verb: m.verb, args });
  }

  touch(lane) {
    this.timers.clearTimeout(lane.idle);
    lane.idle = this.timers.setTimeout(() => this.end(lane, 'idle', 4408), L.IDLE_MS);
  }

  // A tab's own message on its /play socket. True when it was one of these.
  hearTab(ws, m) {
    if (m?.type === 'agent-done') {
      const doing = this.doing.get(m.id);
      if (!doing || doing.lane.tab !== ws) return true;
      this.doing.delete(m.id);
      this.timers.clearTimeout(doing.timer);
      let result = m.result;
      try { if (Buffer.byteLength(JSON.stringify(result ?? null)) > L.MAX_RESULT_BYTES) result = { ok: false, error: 'the answer was too long' }; } catch { result = { ok: false, error: 'no answer' }; }
      say(doing.lane.ws, 'lane:done', { id: doing.id, result: result ?? null });
      return true;
    }
    if (m?.type === 'agent-release') {
      const lane = this.byTab.get(ws);
      if (lane) this.end(lane, 'the tab took the stick back');
      return true;
    }
    return false;
  }

  tabGone(ws) {
    const lane = this.byTab.get(ws);
    if (lane) this.end(lane, 'the tab closed');
  }

  end(lane, reason, code = 1000) {
    if (lane.state === 'gone') return;
    lane.state = 'gone';
    this.timers.clearTimeout(lane.timer);
    this.timers.clearTimeout(lane.idle);
    for (const [key, doing] of this.doing) {
      if (doing.lane !== lane) continue;
      this.timers.clearTimeout(doing.timer);
      this.doing.delete(key);
    }
    if (lane.tab) {
      if (this.byTab.get(lane.tab) === lane) this.byTab.delete(lane.tab);
      this.sendTab(lane.tab, { type: 'agent-gone', reason });
      lane.tab = null;
    }
    this.lanes.delete(lane);
    this.refuse(lane.ws, code, reason);
  }

  // What the server's health line may say: numbers only.
  status() {
    const lanes = [...this.lanes];
    return { lanes: lanes.length, flying: lanes.filter((l) => l.state === 'flying').length, calls: this.doing.size };
  }
}
