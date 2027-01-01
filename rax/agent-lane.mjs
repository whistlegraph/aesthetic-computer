// A native agent authenticates on /agent. The server connects it to one
// available tab of that same account. Esc releases the tab. The keeper can
// also inspect a guest drone by name, limited to READ_VERBS.
// The token travels in the first frame after welcome, never in the URL.
// Agent → server: lane:hello { token, name, drone? } · lane:do { id, verb, args } · lane:end
// lane:missions { token } subscribes to the keeper's own addressed chat, without flying a tab.
// With autoDeploy:1 a worker receives one lane:job at a time. Rax persists
// a successful test receipt before sending lane:deploy (ask-runner.mjs).
// Server → agent: lane:welcome · lane:waiting · lane:flying · lane:done { id, result } · lane:ended { reason }
// Server → tab:   agent-flying { name } · agent-do { id, verb, args } · agent-gone { reason }
// Tab → server:   agent-done { id, result } · agent-release

import { createHash, randomBytes } from 'node:crypto';
import { existsSync, readFileSync } from 'node:fs';
import { mkdir, rename, writeFile } from 'node:fs/promises';
import { resolve } from 'node:path';
import { Ask } from './ask-word.mjs';
import { AskRunner, offlineBoard } from './ask-runner.mjs';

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

// Use only the keeper's own addressed Rax chat for queue titles. Never
// forward prompts, results or arbitrary text from the mission socket.
function askSummary(task) {
  const text = task.replace(/\s+/g, ' ').trim();
  const title = text.replace(/^(?:(?:can|could|would) (?:you|we) |please )+/i, '')
    .replace(/[?.!]+$/, '').trim() || text;
  if (title.length <= 48) return title;
  const cut = title.lastIndexOf(' ', 45);
  return title.slice(0, cut >= 24 ? cut : 45) + '...';
}

// The listener resends IDs after a restart. Match its verified account and
// the full ask ID without saving either identifier or the original chat.
const summaryKey = (sub, id) => createHash('sha256').update(sub).update(':').update(id).digest('hex');
const titleLimit = 64;
const doing = new Set(['working','reviewing','testing','deploying','retrying']);
// Fleet rows carry neither the request nor the worker's output. The legacy
// board stays private to the keeper, even when the two share this strip.
export function combinedBoard(member, keeperBoard) {
  const saved = member.fleetBoard;
  if (!member.signedIn || !member.accountId || saved?.sub !== member.accountId || !saved.board?.asks.length)
    return keeperBoard;
  const remote = saved.board;
  const local = keeperBoard?.asks || [];
  const rows = remote.asks.map(({id,project,prox,status,reason,checks}) => ({
    id:id.slice(0,6),project,prox,status,...(reason && {reason}),...(checks && {checks}),
  }));
  const rank = a => doing.has(a.status) ? 0 : a.status === 'claimed' || a.status === 'queued' ? 1 : 2;
  return {agent:'aesel',machine:keeperBoard?.machine || 'fleet',
    waiting:(keeperBoard?.waiting || 0)+remote.waiting,
    active:local.filter(a=>doing.has(a.status)).length+remote.active,
    asks:[...local,...rows].sort((a,b)=>rank(a)-rank(b)).slice(0,5)};
}
const phases = new Set(['queued', 'working', 'approval', 'retrying', 'paused', 'done', 'failed', 'stopped']);
const label = s => typeof s === 'string' && /^[a-z\d_-]{1,24}$/i.test(s);
const count = n => Number.isSafeInteger(n) && n >= 0;
// (`tickets` is what Aesel's own board calls them: read as it is sent.)
function boardOf(m, summaries, sub) {
  if (!label(m.machine) || !label(m.agent) || !count(m.waiting) ||
      !Array.isArray(m.tickets) || m.tickets.length > 5) return null;
  const asks = [];
  for (const t of m.tickets) {
    if (typeof t?.id !== 'string' || !/^rax-[a-f0-9]{16}$/.test(t.id) || !phases.has(t.status)) return null;
    const summary = summaries.get(summaryKey(sub, t.id.slice(4)));
    asks.push({
      id: t.id.slice(4, 10), status: t.status,
      ...(summary && { summary }),
      ...(label(t.agent) && { agent: t.agent }),
      ...(count(t.helpers) && { helpers: t.helpers }),
      ...(Array.isArray(t.names) && { names: t.names.filter(label).slice(0, 3) }),
      ...(count(t.tokens) && { tokens: t.tokens }),
      ...(Number.isFinite(t.usd) && t.usd >= 0 && { usd: t.usd }),
    });
  }
  return { machine: m.machine, agent: m.agent, waiting: m.waiting, asks };
}

export class AgentLane {
  // verify: async (token) → { sub, handle } for a token AC stands behind, else null.
  // tabsOf: (sub) → [{ ws, handle }], that account's open, signed-in tabs.
  // sendTab: (ws, data) → the server's own send to a tab.
  // guestsOf: (drone) → [{ ws }], the signed-out screens flying under that name (lower case).
  // keeps: (handle) → whether that handle is the keeper, who alone may read a guest.
  // queue: the keeper's lasting Aesel queue (aesel-queue.mjs). Without one an addressed line lives only as long as the socket.
  constructor({ verify, tabsOf, sendTab, stateDir, queue = null, guestsOf = () => [], keeps = () => false, timers = { setTimeout, clearTimeout } } = {}) {
    Object.assign(this, { verify, tabsOf, sendTab, guestsOf, keeps, timers, queue });
    this.lanes = new Set();
    this.byTab = new Map(); // tab socket → the lane flying it
    this.doing = new Map(); // call id → { lane, id, timer }
    this.missions = null;
    this.summaries = new Map();
    this.saved = Promise.resolve();
    this.stateDir = stateDir;
    if (stateDir) {
      this.titleFile = resolve(stateDir, 'ask-titles.json');
      try {
        const rows = JSON.parse(readFileSync(existsSync(this.titleFile) ? this.titleFile : resolve(stateDir, 'ticket-titles.json'), 'utf8')); // (its name before 2026-12-14)
        if (Array.isArray(rows)) for (const row of rows.slice(-titleLimit)) {
          if (Array.isArray(row) && typeof row[0] === 'string' && /^[a-f0-9]{64}$/.test(row[0]) &&
              typeof row[1] === 'string' && row[1].length <= 48) this.summaries.set(row[0], row[1]);
        }
      } catch {} // Missing or damaged titles must not prevent a room from starting.
    }
  }

  rememberTitle(lane, id, title) {
    this.summaries.set(summaryKey(lane.sub, id), title);
    if (this.summaries.size > titleLimit) this.summaries.delete(this.summaries.keys().next().value);
    if (this.titleFile) this.saved = this.saved.then(async () => {
      await mkdir(this.stateDir, { recursive:true });
      const temp = this.titleFile + '.tmp';
      await writeFile(temp, JSON.stringify([...this.summaries]), { mode:0o600 });
      await rename(temp, this.titleFile);
    }).catch(() => console.warn('Rax could not save ask titles'));

    // A board may arrive before its receipt. Update that row immediately.
    const index = lane.boardIds?.indexOf('rax-' + id);
    if (index >= 0) {
      lane.board.asks[index].summary = title;
      for (const member of this.tabsOf(lane.sub)) this.syncBoard(member);
    }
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
      if (!['lane:hello', 'lane:missions'].includes(m.type) || typeof m.token !== 'string' || !m.token || m.token.length > 4096) return this.end(lane, 'Bad hello', 4400);
      lane.state = 'verifying';
      this.timers.clearTimeout(lane.timer);
      let who = null;
      try { who = await this.verify(m.token); } catch {}
      if (lane.state !== 'verifying') return; // (Left while the token was checked.)
      if (!who?.sub) return this.end(lane, 'Unauthorized', 4401);
      if (m.type === 'lane:missions') {
        if (!this.keeps(who.handle)) return this.end(lane, 'Keeper only', 4403);
        if (this.missions) return this.end(lane, 'Another session is listening', 4409);
        if (m.autoDeploy !== undefined && (m.autoDeploy !== 1 || !this.queue || !label(m.machine)))
          return this.end(lane, 'Bad worker request', 4400);
        this.missions = Object.assign(lane, { state: 'missions', sub: who.sub, pending: new Map() });
        this.touch(lane);
        if (m.autoDeploy === 1) {
          if (typeof m.model === 'string' && /^[a-z0-9][a-z0-9./_-]{0,63}$/i.test(m.model))
            lane.model = m.model;
          if (typeof m.codex === 'boolean') lane.codex = true;
          lane.runner = new AskRunner({
            queue:this.queue, sub:who.sub, machine:m.machine, title:askSummary,
            signedIn:m.codex === true, codeHandle:m.code === true ? who.handle : undefined,
            connected:() => this.missions === lane,
            timers:this.timers,
            send:({type,...data}) => say(lane.ws, type, data),
            board:board => {
              lane.board = board;
              for (const member of this.tabsOf(lane.sub)) this.syncBoard(member);
            },
            fault:() => this.end(lane, 'Could not checkpoint ask', 1011),
          });
          say(lane.ws, 'lane:listening', { handle:who.handle, autoDeploy:1 });
          return lane.runner.receive();
        }
        say(lane.ws, 'lane:listening', { handle: who.handle });
        // 🎫 What was asked while nobody listened is handed over now, oldest first.
        for (const ask of this.queue?.list('open').slice(0, 20) || []) this.deliver(lane, ask);
        return;
      }
      if (m.drone !== undefined) {
        if (typeof m.drone !== 'string' || !DRONE.test(m.drone)) return this.end(lane, 'Bad hello', 4400);
        if (!this.keeps(who.handle)) return this.end(lane, 'only the keeper reads a guest drone', 4403);
        lane.drone = m.drone.toLowerCase();
      }
      if ([...this.lanes].filter((l) => l.sub === who.sub && l.state !== 'gone' && l !== this.missions).length >= L.MAX_PER_ACCOUNT) return this.end(lane, 'Too many agents', 4429);
      Object.assign(lane, { sub: who.sub, handle: who.handle || null, state: 'finding', until: Date.now() + L.FIND_MS });
      if (typeof m.name === 'string' && NAME.test(m.name)) lane.name = m.name;
      return this.find(lane);
    }
    if (m.type === 'lane:end') return this.end(lane, 'the agent ended it', 1000);
    if (lane === this.missions) {
      if (m.type === 'lane:ping') { this.touch(lane); return say(lane.ws, 'lane:pong'); }
      if (lane.runner) {
        if (m.type === 'lane:report') await lane.runner.receive(m);
        if (m.type === 'lane:login' && lane.login && lane.login.id === m.id) {
          const {member,ws} = lane.login;
          // A reply is private to the authenticated socket that requested
          // it. The URL is fixed here. No provider token enters Rax.
          const note = text => {
            if (member.ws === ws && ws.readyState === 1 && member.signedIn &&
                member.accountId === lane.sub && this.keeps(member.handle))
              this.sendTab(ws,{type:'said',seat:-1,name:'Aesel',text});
          };
          if (typeof m.ready === 'boolean') {
            lane.login = null;
            note(m.ready ? 'Codex connected' : 'Sign-in ended. Type aesel login to retry.');
            if (m.ready) await lane.runner.receive({type:'signed-in'});
          } else if (!lane.login.shown && typeof m.code === 'string' && /^[A-Z0-9]{4,6}-[A-Z0-9]{4,6}$/.test(m.code)) {
            lane.login.shown = true;
            note('auth.openai.com/codex/device · '+m.code);
          }
        }
        return;
      }
      if (m.type === 'lane:tickets') {
        const board = boardOf(m, this.summaries, lane.sub);
        if (!board) return;
        lane.machine = board.machine;
        this.settleFromBoard(m.tickets, board.machine);
        lane.boardIds = m.tickets.map(t => t.id);
        lane.board = board;
        for (const member of this.tabsOf(lane.sub)) this.syncBoard(member);
      }
      if (m.type === 'lane:ack') lane.pending.get(m.id)?.(m.ok === true ? 'queued' : 'not queued');
      return;
    }
    if (m.type === 'lane:cancel') {
      for (const [key, doing] of this.doing) {
        if (doing.lane !== lane || doing.id !== ID(m.id) || !doing.sample) continue;
        this.timers.clearTimeout(doing.timer);
        this.doing.delete(key);
        this.sendTab(lane.tab, { type: 'agent-cancel', id: key });
      }
      return;
    }
    if (m.type === 'lane:do') return this.call(lane, m);
  }

  syncBoard(member) {
    const lane = this.missions;
    if (!member.signedIn || !member.accountId) return;
    const keeper = this.keeps(member.handle) && (lane ? member.accountId === lane.sub && lane.board : offlineBoard(this.queue,member.accountId,askSummary));
    const board = combinedBoard(member,keeper);
    if (board) this.sendTab(member.ws, { type: 'aesel-board', board });
  }

  refreshQueue(sub) {
    if (this.missions?.runner) return this.missions.runner.show();
    if (this.missions) return; // A terminal sends its own board.
    for (const member of this.tabsOf(sub)) {
      if (!member.signedIn || !this.keeps(member.handle)) continue;
      const board = combinedBoard(member,offlineBoard(this.queue,sub,askSummary));
      this.sendTab(member.ws, { type:'aesel-board', board });
    }
  }

  keeperStatus(member,line) {
    if (!this.queue || !member.signedIn || !member.accountId || !this.keeps(member.handle)) return false;
    const id = /^status\s+([a-f0-9]{6}|[a-f0-9]{16})$/i.exec(line)?.[1].toLowerCase();
    if (!id) return false;
    const rows = this.queue.list('all').filter(a=>a.id.startsWith(id));
    if (!rows.length) return false;
    const [ask] = rows;
    const status = ask.status==='done' && ask.run?.phase!=='live' ? 'done' :
      ask.run?.phase || (ask.status==='open' ? 'queued' : ask.status);
    const text = rows.length!==1 ? 'Use the full ask ID' :
      [ask.id.slice(0,6),status,ask.run?.detail || ask.run?.reason].filter(Boolean).join(' ');
    this.sendTab(member.ws,{type:'said',seat:-1,name:'Aesel',text});
    return true;
  }

  // Use the socket's verified account, never a name or ID supplied in chat.
  // The receipt goes to that socket alone. No replay across reconnects.
  // heard: (ask) → when the queue has kept it (server.mjs grants a spoken one its recording).
  mission(member, text, { source = 'chat', room = null, commentId, heard = () => {} } = {}) {
    const lane = this.missions;
    if (!member.signedIn || !member.accountId || !this.keeps(member.handle)) return false;
    const match = /^aesel\s+(.+)$/i.exec(text);
    if (!match) return false;
    const ws = member.ws;
    const note = text => this.sendTab(ws, { type: 'said', seat: -1, name: 'Aesel', text });
    const live = lane && member.accountId === lane.sub;
    const task = match[1].trim();
    // TikTok can submit tasks, but cannot control the worker.
    const remote = source === 'tiktok';
    const waiting = () => this.queue ? ` · ${this.queue.list('open').length} waiting` : '';
    if (/^(?:codex )?login(?:\s|$)/i.test(task)) {
      if (remote) return false;
      if (!/^(?:codex )?login$/i.test(task)) note('Enter the code at auth.openai.com/codex/device');
      else if (!live || !lane.codex) note('Codex worker offline');
      else if (source !== 'chat') note('Type aesel login to sign in');
      else if (lane.login && Date.now() - lane.login.at < 10000) note('Sign-in in progress');
      else {
        const id = token();
        lane.login = {id,member,ws,at:Date.now()};
        say(lane.ws,'lane:login',{id});
      }
      return true;
    }
    if (/^(pause|resume)$/i.test(task) && (remote || !live || lane.runner)) {
      if (remote) return false;
      if (!live) note('Loop off'+waiting());
      else void lane.runner.receive({type:task.toLowerCase()}).then(() => {
        if (this.missions === lane) note((lane.runner.paused ? 'Paused' : 'Listening')+waiting());
      });
      return true;
    }
    const retry = /^retry(?:\s+([a-f0-9]{6}|[a-f0-9]{16}))?$/i.exec(task);
    if (retry) {
      if (remote) return false;
      const id = retry[1]?.toLowerCase();
      if (!id || source !== 'chat') note('Type aesel retry and the six-character ask ID');
      else if (!live || !lane.runner) note('Worker offline');
      else if (lane.runner.retry(id)) note(`${Ask} ${id.slice(0,6)} queued again`);
      else note('No matching ask available to retry');
      return true;
    }
    if (/^(?:status|deploy|skip)(?:\s+[a-f0-9]{6,40})?$/i.test(task)) {
      if (remote) return false;
      const ask = live && lane.runner?.current();
      this.syncBoard(member);
      const state = ask ? ask.id.slice(0,6) + ' ' + ask.run.phase : live ? 'Listening' : 'Loop off';
      const coding = live && lane.runner?.codeHandle ? ' · code' : '';
      const login = live && lane.codex && !lane.runner.signedIn ? ' · type aesel login' : '';
      note((live && lane.runner?.paused ? 'Paused' : state) + waiting() + (live && lane.model ? ' · '+lane.model : '') + coding + login);
      return true;
    }
    if (/^stop$/i.test(task)) {
      if (remote) return false;
      if (!live) note('Loop off' + waiting());
      else { note('Stopped listening'); this.end(lane, 'Stopped in Rax'); }
      return true;
    }
    // 🎫 Kept first, then handed over: a line said while Aesel is away waits in the queue.
    const ask = this.queue?.add({ task, from: member.handle, source, room, commentId });
    if (this.queue && !ask) { note('Could not save this ask'); return true; }
    if (ask) heard(ask);
    if (!live) {
      this.syncBoard(member);
      note(ask ? `${Ask} ${ask.id.slice(0, 6)} saved for Aesel` : 'Loop off. Use /rax loop on in Aesel.');
      return true;
    }
    if (lane.runner) {
      note(`${Ask} ${ask.id.slice(0,6)} queued`);
      void lane.runner.receive();
    } else this.deliver(lane, ask || { id: token(), task }, note);
    return true;
  }

  // Hand one ask to the listening Aesel; `note` tells the asker what became of it.
  deliver(lane, { id, task }, note = () => {}) {
    if (lane.pending.has(id)) return;
    const finish = result => {
      if (!lane.pending.delete(id)) return;
      this.timers.clearTimeout(timer);
      if (result === 'queued') {
        this.rememberTitle(lane, id, askSummary(task));
        this.queue?.settle(id, 'claim', { by: lane.machine || 'aesel' });
      }
      note(`${Ask} ${id.slice(0, 6)} ${result}${result !== 'queued' && this.queue?.get(id) ? ' · kept in the queue' : ''}`);
    };
    const timer = this.timers.setTimeout(() => finish('delivery unknown'), 8000);
    lane.pending.set(id, finish);
    if (!say(lane.ws, 'lane:mission', { id, task })) finish('not queued');
  }

  // An ask made over HTTP goes straight to a listening Aesel too.
  offer(ask) {
    if (this.missions?.runner) return void this.missions.runner.receive();
    if (this.missions && ask) this.deliver(this.missions, ask);
  }

  // 🎫 The listener's board says what became of each ask; the queue keeps it.
  settleFromBoard(rows, machine) {
    if (!this.queue) return;
    const action = { working: 'claim', approval: 'claim', retrying: 'claim', paused: 'claim', done: 'done', failed: 'failed', stopped: 'drop' };
    const status = { claim: 'claimed', done: 'done', failed: 'failed', drop: 'dropped' };
    for (const row of rows) {
      const ask = this.queue.get(row.id.slice(4)), act = action[row.status];
      if (!ask || ask.run || !act || ask.status === status[act]) continue;
      if (act === 'claim' && ask.status !== 'open') continue; // (a settled ask is not taken up again by an old board)
      this.queue.settle(ask.id, act, { by: machine, ...(row.status === 'stopped' && { note: 'stopped in Aesel' }) });
    }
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
    const sample = m.verb === 'perf' && args[0]?.sampleMs !== undefined;
    this.doing.set(key, { lane, id, timer, sample });
    this.touch(lane);
    this.sendTab(lane.tab, { type: 'agent-do', id: key, verb: m.verb, args });
  }

  touch(lane) {
    this.timers.clearTimeout(lane.idle);
    lane.idle = this.timers.setTimeout(() => this.end(lane, 'idle', 4408), lane === this.missions ? 65000 : L.IDLE_MS);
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
    if (lane === this.missions) {
      if (lane.board) {
        for (const member of this.tabsOf(lane.sub)) {
          const board = lane.runner && member.signedIn && this.keeps(member.handle)
            ? offlineBoard(this.queue,lane.sub,askSummary) : null;
          this.sendTab(member.ws, { type: 'aesel-board', board:combinedBoard(member,board) });
        }
      }
      this.missions = null;
      for (const finish of lane.pending.values()) finish('delivery unknown');
    }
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
