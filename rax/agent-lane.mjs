// 🛸 The agent lane (2026-12-09): an agent holding your AC token (Aesel's RAX
// cockpit) flies the drone in your own open rax tab. It dials /rax/agent with
// no Origin (a page is refused: a piece can hold its person's token), says
// hello with the token in its first frame (never the address, which is
// logged), and this server looks up only that account's own signed-in tabs
// and asks them. Nothing flies until someone at a tab says yes (⏎ there).
// After that each ask is one call of the page's own agent surface (agent.mjs:
// rax.state(), walkTo(), look() …), run by the page and answered by it, so
// the room still sees a player and nothing else. The tab can take the stick
// back at any time; closing either end ends the lane.
//
// 🔎 A guest drone, by its name (2026-12-12, @jeffrey: "through a drone guest
// name cuz its unique"): the keeper's agent may say `drone` in its hello. The
// server then finds the signed-out screen flying under that name and reads
// it at once, with no ⏎ (a phone or a TV has none to press): the plate shows
// there, and only the calls that change nothing pass (READ_VERBS). A drone's
// name is shown to the whole room, so the name is never the key: the keeper's
// token is, as it is for sending a drone away.
//
// Agent → server: lane:hello { token, name, drone? } · lane:do { id, verb, args } · lane:end
// Server → agent: lane:welcome · lane:waiting · lane:asking · lane:flying · lane:done { id, result } · lane:ended { reason }
// Server → tab:   agent-ask { ask, name } · agent-ask-over { ask } · agent-flying { name } · agent-do { id, verb, args } · agent-gone { reason }
// Tab → server:   agent-answer { ask, yes } · agent-done { id, result } · agent-release

import { randomBytes } from 'node:crypto';

export const VERBS = Object.freeze(['state', 'describe', 'walkTo', 'look', 'move', 'stop', 'use', 'drop', 'jump', 'say', 'perf', 'stats']);
export const READ_VERBS = Object.freeze(['state', 'describe', 'perf', 'stats']); // (all a guest drone's lane may ask: three that change nothing, and that screen's own ` panel)
export const LANE_LIMITS = Object.freeze({
  HELLO_MS: 5000, // A socket that has not said hello by then is dropped.
  FIND_MS: 5 * 60 * 1000, // How long an agent waits for a tab to say yes.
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
    this.asks = new Map(); // ask → { lane, tab }
    this.doing = new Map(); // call id → { lane, id, timer }
  }

  // An agent's socket, already upgraded on /agent (the server refused a page).
  attach(ws) {
    if (this.lanes.size >= L.MAX_LANES) return this.refuse(ws, 4429, 'Busy');
    const lane = { ws, sub: null, handle: null, drone: null, name: 'an agent', state: 'hello', tab: null, asked: new Map(), told: false, timer: null, idle: null, until: 0 };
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

  // Ask every one of this account's tabs not flown or asked already; look
  // again every couple of seconds, so a tab opened after the hello is found.
  find(lane) {
    if (lane.state !== 'finding' && lane.state !== 'asking') return;
    if (lane.drone) return this.findGuest(lane);
    if (Date.now() > lane.until) return this.end(lane, lane.asked.size ? 'nobody said yes at the tab' : `no rax tab signed in as ${lane.handle ? '@' + lane.handle : 'you'}`, 4408);
    let tabs = [];
    try { tabs = this.tabsOf(lane.sub) || []; } catch {}
    for (const tab of tabs) {
      if (this.byTab.has(tab.ws) || lane.asked.has(tab.ws)) continue;
      const ask = token();
      lane.asked.set(tab.ws, ask);
      this.asks.set(ask, { lane, tab: tab.ws });
      this.sendTab(tab.ws, { type: 'agent-ask', ask, name: lane.name });
    }
    if (lane.asked.size && lane.state === 'finding') {
      lane.state = 'asking';
      say(lane.ws, 'lane:asking', { tabs: lane.asked.size, handle: lane.handle });
    } else if (!lane.asked.size && !lane.told) {
      lane.told = true;
      say(lane.ws, 'lane:waiting', { handle: lane.handle });
    }
    lane.timer = this.timers.setTimeout(() => this.find(lane), L.FIND_EVERY_MS);
  }

  // The keeper's lane to a guest drone: the first screen under that name that no lane holds, read from now.
  findGuest(lane) {
    if (Date.now() > lane.until) return this.end(lane, `no guest drone called ${lane.drone}`, 4408);
    let guests = [];
    try { guests = this.guestsOf(lane.drone) || []; } catch {}
    const guest = guests.find((g) => !this.byTab.has(g.ws));
    if (guest) {
      Object.assign(lane, { state: 'flying', tab: guest.ws });
      this.byTab.set(guest.ws, lane);
      this.touch(lane);
      this.sendTab(guest.ws, { type: 'agent-flying', name: lane.name });
      return void say(lane.ws, 'lane:flying', { handle: lane.handle, drone: lane.drone });
    }
    if (!lane.told) {
      lane.told = true;
      say(lane.ws, 'lane:waiting', { handle: lane.handle, drone: lane.drone });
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
    if (m?.type === 'agent-answer') {
      const asked = this.asks.get(m.ask);
      if (!asked || asked.tab !== ws) return true;
      const { lane } = asked;
      if (!m.yes) {
        this.asks.delete(m.ask);
        this.end(lane, 'the tab said no', 4403);
        return true;
      }
      if (lane.state !== 'asking' || this.byTab.has(ws)) return true;
      this.timers.clearTimeout(lane.timer);
      this.dropAsks(lane, ws);
      Object.assign(lane, { state: 'flying', tab: ws });
      this.byTab.set(ws, lane);
      this.touch(lane);
      this.sendTab(ws, { type: 'agent-flying', name: lane.name });
      say(lane.ws, 'lane:flying', { handle: lane.handle });
      return true;
    }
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

  // A tab's socket closed: a lane flying it ends; an ask waiting on it lapses.
  tabGone(ws) {
    const lane = this.byTab.get(ws);
    if (lane) return this.end(lane, 'the tab closed');
    for (const [ask, asked] of this.asks) {
      if (asked.tab !== ws) continue;
      this.asks.delete(ask);
      asked.lane.asked.delete(ws);
    }
  }

  // Every ask this lane made, said over to the tabs it was made of (but one).
  dropAsks(lane, keep = null) {
    for (const [tab, ask] of lane.asked) {
      this.asks.delete(ask);
      if (tab !== keep) this.sendTab(tab, { type: 'agent-ask-over', ask });
    }
    lane.asked.clear();
  }

  end(lane, reason, code = 1000) {
    if (lane.state === 'gone') return;
    lane.state = 'gone';
    this.timers.clearTimeout(lane.timer);
    this.timers.clearTimeout(lane.idle);
    this.dropAsks(lane);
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
