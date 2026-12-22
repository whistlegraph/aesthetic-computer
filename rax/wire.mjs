// 📡 The wire, watched (2026-12-09, @jeffrey: "lets make sure we are debugging
// our udp / sockets", "build the networking analysis and reporting and
// telemetry", "so we can understand our behavior"). How each lane brings the
// room's word, so a skip in the picture can be put down to the wire or to this
// machine (stalls.mjs has the machine's side). Only numbers and fixed labels,
// with no handles, rooms or diagnostic text.
//
//   ws    the ordered socket, which carries every snapshot. `late` is how far
//         behind the server's grid of ticks one landed: its arrival less the
//         earliest any has landed lately. A `clump` is one landing on another's
//         heels (under 2 ms), `quiet` the longest silence. A late one that came
//         within a frame of a long frame here (`own`) was held up by this page,
//         not by the wire (`wire`).
//   udp   the datagram lane (movement-channel.mjs): unordered, never sent
//         again. Up, a copy of each batch of commands (`up`); down, this body's
//         correction while the socket lags (`fixIn`), the other bodies every
//         tick (`bodiesIn`), balls (`ballsIn`), whole snapshots (`snapsIn`). `first` counts the others' ticks
//         it brought before the socket did, `lead` by how much on average,
//         `stale` the ones it brought after; `wsFirst` the ones the socket won.
//   repairs counts requests acted on. backupSent and backupReceived are
//         batches and accepted corrections on the movement-only WebSocket.
//         packedIn counts decoded binary body packets.
//   fix   how far the server's word moved this body from where it was
//         predicted: how often (`fixes`), the mean and the most (cm), and how
//         many came by datagram. A centimetre is a nudge; a metre is a cut.
//   body  how far behind its newest word another body is played (its clock's
//         delay, ms, the most), and the frames it was guessed past that word.
//   rtt   the socket's round trip (connection.mjs), and `rttUdp` the datagram
//         lane's own, from the stamp a receipt hands back, when it is open.
//         The page times both on its drawing thread, so a slow frame is in them:
//         `srvRtt` is the server's own ping to the same page, without it.
// The server adds its side of the lane to each row (server.mjs): datagrams it
// sent and dropped for the budget, and the socket's backlog.
export const WIRE_REPORT_MS = 5000, WIRE_PANEL_MS = 1000, LATE_MS = 25;

const RECOVERY = ['repairs', 'backupSent', 'backupReceived', 'packedIn'];
// Only present during Raxball. Keep totals and peaks separate so a brief
// hitch isn't averaged away over a long visit. Never record poses or seats.
const ballTotals = ['ballFrames', 'ballPackets', 'ballFast', 'ballOld', 'ballHolds', 'ballSkips',
  'ballPreviews', 'ballConfirms', 'ballRejects'];
const ballPeaks = ['ballGapMs', 'ballAgeMs', 'ballJumpCm', 'ballEchoMs'];
const ballFields = [...ballTotals, ...ballPeaks];
const ballStats = () => Object.fromEntries(ballFields.map(key => [key, 0]));

class Tally {
  constructor(at, up) {
    Object.assign(this, { at, up, late: [], frames: 0, long: 0, ws: 0, clump: 0, quiet: 0, own: 0, wire: 0,
      repairs: 0, backupSent: 0, backupReceived: 0, packedIn: 0,
      fixIn: 0, bodiesIn: 0, ballsIn: 0, snapsIn: 0, first: 0, wsFirst: 0, lead: 0, stale: 0,
      fixes: 0, fixSum: 0, fixMax: 0, fixUdp: 0, delay: 0, guessed: 0 });
  }
  read(now, open, up, backup) {
    const late = this.late.sort((a, b) => a - b);
    const q = (p) => late.length ? Math.round(late[Math.min(late.length - 1, Math.floor(p * late.length))]) : 0;
    return {
      ms: Math.round(now - this.at), frames: this.frames, long: this.long,
      ws: this.ws, late50: q(0.5), late95: q(0.95), lateMax: q(1), clump: this.clump, quiet: Math.round(this.quiet), own: this.own, wire: this.wire,
      udp: open ? 1 : 0, up: Math.max(0, up - this.up), fixIn: this.fixIn, bodiesIn: this.bodiesIn, ballsIn: this.ballsIn, snapsIn: this.snapsIn,
      backup: backup ? 1 : 0, repairs: this.repairs, backupSent: this.backupSent,
      backupReceived: this.backupReceived, packedIn: this.packedIn,
      first: this.first, wsFirst: this.wsFirst, lead: this.first ? Math.round(this.lead / this.first) : 0, stale: this.stale,
      fixes: this.fixes, fixCm: this.fixes ? Math.round((this.fixSum / this.fixes) * 100) : 0, fixMaxCm: Math.round(this.fixMax * 100), fixUdp: this.fixUdp,
      delay: Math.round(this.delay), guessed: this.guessed,
      ...this.ball,
    };
  }
}

export class WireWatch {
  constructor(now = () => performance.now()) {
    this.now = now;
    this.reset();
  }
  reset() {
    this.up = 0;
    this.open = this.backup = false;
    this.totals = {};
    this.rtcState = this.rtcReason = this.rtcAttempts = this.rtcOpens = undefined;
    const at = this.now();
    this.hz = 60;
    this.floor = this.floorNext = Infinity; // (the earliest landing, kept in two halves so it can rise again when the route gets longer)
    this.floorAt = at;
    this.heardAt = null;
    this.busyAt = -1e9;
    this.bodyTicks = new Map(); // tick → when a datagram brought the others' bodies, or -1 once the socket has
    this.panel = new Tally(at, this.up);
    this.report = new Tally(at, this.up);
    this.shown = null; // the last whole second, for the ` panel
  }
  each(fn) { fn(this.panel); fn(this.report); }
  // 🙈 The page was hidden, or is seen again. A hidden page's messages are held
  // back by the browser, some for minutes: what landed meanwhile says nothing
  // of the wire (2026-12-19: one page's "worst late" read 207 s). The tallies
  // begun are let go and the grid is found again from the next snapshot.
  rest(now = this.now()) {
    this.floor = this.floorNext = Infinity;
    this.floorAt = now;
    this.heardAt = null;
    this.busyAt = -1e9;
    this.bodyTicks.clear();
    this.panel = new Tally(now, this.up);
    this.report = new Tally(now, this.up);
  }
  // A frame began `gap` after the last, and the one before it took `work`.
  frame(gap, work, now) {
    const long = gap > LATE_MS || work > LATE_MS;
    if (long) this.busyAt = now;
    this.each((t) => { t.frames++; if (long) t.long++; });
  }
  // A full datagram competes for the same tick as a compact body update.
  // Only the ordered copy measures WebSocket pacing, even if it arrives last.
  snapshot(tick, at, hz, others, viaUdp) {
    if (viaUdp) this.datagram('snapshot', tick, at, others);
    else this.socket(tick, at, hz, others);
  }
  // A snapshot off the socket, landing `at`. `hz`: the room's ticks a second
  // (the debug clock changes it). `others`: whether it has bodies besides this one.
  socket(tick, at, hz, others) {
    if (hz !== this.hz) { this.hz = hz; this.floor = this.floorNext = Infinity; }
    if (at - this.floorAt > WIRE_REPORT_MS) { this.floor = this.floorNext; this.floorNext = Infinity; this.floorAt = at; }
    const offset = at - (tick * 1000) / hz;
    this.floorNext = Math.min(this.floorNext, offset);
    const late = offset - Math.min(this.floor, this.floorNext), gap = this.heardAt === null ? 0 : at - this.heardAt;
    this.heardAt = at;
    const own = late > LATE_MS && Math.abs(at - this.busyAt) < 50;
    this.each((t) => {
      t.ws++;
      if (t.late.length < 1000) t.late.push(late);
      if (gap > 0 && gap < 2) t.clump++;
      t.quiet = Math.max(t.quiet, gap);
      if (late > LATE_MS) own ? t.own++ : t.wire++;
    });
    if (!others) return;
    const by = this.bodyTicks.get(tick);
    if (by >= 0) this.each((t) => { t.first++; t.lead += at - by; });
    else if (this.open) this.each((t) => t.wsFirst++);
    this.bodyTicks.set(tick, -1);
    this.trim(tick);
  }
  datagram(kind, tick, at, others = false) {
    if (kind === 'bodies' || (kind === 'snapshot' && others)) {
      const by = this.bodyTicks.get(tick);
      if (by === -1) this.each((t) => t.stale++);
      else if (by === undefined) { this.bodyTicks.set(tick, at); this.trim(tick); }
    }
    this.each((t) => { if (kind === 'fix') t.fixIn++; else if (kind === 'bodies') t.bodiesIn++; else if (kind === 'snapshot') t.snapsIn++; else t.ballsIn++; });
  }
  trim(tick) {
    if (this.bodyTicks.size < 240) return;
    for (const k of this.bodyTicks.keys()) if (k < tick - 120) this.bodyTicks.delete(k);
  }
  // The server moved this body `metres` from where it was predicted, by `lane`.
  fix(metres, lane) {
    this.each((t) => { t.fixes++; t.fixSum += metres; t.fixMax = Math.max(t.fixMax, metres); if (lane === 'udp') t.fixUdp++; });
  }
  // Another body drawn this frame, `delay` ticks behind its newest word, guessed past it or not.
  body(delay, guessed) {
    const ms = (delay * 1000) / this.hz;
    this.each((t) => { if (ms > t.delay) t.delay = ms; if (guessed) t.guessed++; });
  }
  eachBall(fn) {
    fn(this.panel.ball ??= ballStats());
    fn(this.report.ball ??= ballStats());
  }
  ballPacket(accepted, fast, gapMs = 0) {
    this.eachBall(t => {
      if (!accepted) { t.ballOld++; return; }
      t.ballPackets++;
      if (fast) t.ballFast++;
      t.ballGapMs = Math.max(t.ballGapMs, Math.round(gapMs));
    });
  }
  ballKick(outcome, elapsed = 0) {
    this.eachBall(t => {
      if (outcome === 'preview') t.ballPreviews++;
      else if (outcome === 'confirmed') {
        t.ballConfirms++;
        t.ballEchoMs = Math.max(t.ballEchoMs, Math.round(elapsed));
      } else t.ballRejects++;
    });
  }
  ballFrame(age, held, jump, gapMs = 0) {
    this.eachBall(t => {
      t.ballFrames++;
      if (held) t.ballHolds++;
      if (jump > .1) t.ballSkips++;
      t.ballGapMs = Math.max(t.ballGapMs, Math.round(gapMs));
      t.ballAgeMs = Math.max(t.ballAgeMs, Math.round(age * 1000));
      t.ballJumpCm = Math.max(t.ballJumpCm, Math.round(jump * 100));
    });
  }
  // The datagram lane's state, as movement-channel.mjs counts it (a new lane counts from nothing).
  lane(status) {
    const { open, sent = 0, rtcState, rtcReason, rtcAttempts, rtcOpens } = status;
    this.backup = !!status.backup;
    for (const k of RECOVERY) {
      const total = status[k] ?? 0, last = this.totals[k] ?? 0;
      if (last !== total) this.each(t => { t[k] += total < last ? total : total - last; });
      this.totals[k] = total;
    }
    this.rtcState = rtcState;
    this.rtcReason = rtcReason;
    this.rtcAttempts = rtcAttempts;
    this.rtcOpens = rtcOpens;
    if (sent < this.up) this.each((t) => { t.up = 0; });
    this.open = !!open;
    this.up = sent;
  }
  // Each frame: closes the panel's second and the report's five seconds when
  // they are due. A row to send, or null.
  tick(now, regional) {
    if (now - this.panel.at >= WIRE_PANEL_MS) { this.shown = this.panel.read(now, this.open, this.up, this.backup); this.panel = new Tally(now, this.up); }
    if (now - this.report.at < WIRE_REPORT_MS) return null;
    const row = this.report.read(now, this.open, this.up, this.backup);
    this.report = new Tally(now, this.up);
    const relays = regional?.takeRelays?.();
    if (relays) row.relays = relays;
    if (this.rtcState) Object.assign(row, { rtcState: this.rtcState, rtcReason: this.rtcReason,
      rtcAttempts: this.rtcAttempts, rtcOpens: this.rtcOpens });
    return row.ws || row.bodiesIn || row.fixIn || row.snapsIn || row.backupReceived || row.ballFrames || relays ? row : null;
  }
  reading() { return this.shown; }
}

// 🚰 Whether this tick's snapshot waits its turn out (server.mjs). On 2026-12-20 the server stood 170–195 KB behind to a
// seat in the US, a camera in Toronto and a guest in Malaysia in the same five seconds: the stall was this box's, not
// theirs. Each page then got two to four seconds of old ticks in order, and all three were closed as "too slow" at
// once. A snapshot is the whole room and the next one replaces it, so past about 0.4 s of them queued (24 ticks, and
// never under 32 KB, which a late clock's catch-up ticks reach by themselves) the new one is not added to the pile.
export const snapshotHeld = (queued, size) => queued > Math.max(32768, size * 24);

// The server's side: a row as a page sent it, kept only if it is one.
export const WIRE_NUMBERS = ['ms', 'frames', 'long', 'ws', 'late50', 'late95', 'lateMax', 'clump', 'quiet', 'own', 'wire',
  'rtcAttempts', 'rtcOpens', 'backup', ...RECOVERY, 'udp', 'up', 'fixIn', 'bodiesIn', 'ballsIn', 'snapsIn', 'first', 'wsFirst', 'lead', 'stale',
  'fixes', 'fixCm', 'fixMaxCm', 'fixUdp', 'delay', 'guessed', 'rtt', 'rttUdp', 'srvRtt', 'srvSent', 'srvDropped', 'srvQueued', 'srvHeld',
  ...ballFields];
const AGENTS = ['app', 'safari', 'chrome', 'firefox', 'opera', 'other'];
export function browserFamily(ua) {
  if (/\b(?:OPR|OPiOS|Opera)(?:\/| )/i.test(ua)) return 'opera';
  if (/firefox/i.test(ua)) return 'firefox';
  if (/chrome|chromium|crios/i.test(ua)) return 'chrome';
  return /safari/i.test(ua) ? 'safari' : 'other';
}
// A browser none of the families above names says what it is made of: the product names of its user agent, without their
// versions ("Mozilla AppleWebKit Mobile Instagram"). Never the whole string: names only, six at most.
export function engineNames(ua) {
  const names = [];
  for (const [, name] of String(ua || '').matchAll(/([A-Za-z][A-Za-z.]{1,23})\//g)) if (!names.includes(name) && names.length < 6) names.push(name);
  return names.join(' ').slice(0, 60);
}
// What sort of page a row is from, as the server knows it (never who): a body
// in a seat, a guest's trial, a drone, an FF1's screen, or someone looking on.
export const WIRE_KINDS = ['seat', 'trial', 'drone', 'ff1', 'watch'];
// How the connection before this one ended, as the page saw it: the server said it was stopping, a release's new page was taken,
// the page was reloaded or left, the socket was cut, it was closed in order, or the room went quiet and the page gave it up.
export const WIRE_ENDS = ['restart', 'release', 'reload', 'dropped', 'closed', 'timed-out', 'rerouted'];
// 🧊 What one of the server's own stops was made of, from what its record counted (server.mjs `held`): a single named piece of
// work between two turns of the loop, a collection of garbage, or the turn before it (the world's steps, or its snapshots and sends).
// Half the gap is enough to name it; a stop none of them fills was something off this process's record. Before any of them:
// a stop the process had little processor time in (`cpu`) was not this code's at all.
export function stallCause(stall) {
  const { gap = 0, own = 0, step = 0, send = 0, heldMs = 0, gc = 0, cpu } = stall || {};
  // The whole process (every thread of it) had the processor for under a third of the stop: the machine was busy elsewhere.
  if (Number.isFinite(cpu) && cpu * 3 < gap) return 'starved';
  if (heldMs * 2 >= gap && stall.held) return stall.held;
  if (gc * 2 >= gap && gc > 0) return 'collection';
  if (own * 2 >= gap && own > 0) return !(step > 0 || send > 0) ? 'the turn before' : step >= send ? 'the world’s step' : 'snapshots and sends';
  return 'off the record';
}
// How many of the stops each cause made, most first.
export function stallCauses(loop = []) {
  const count = {};
  for (const stall of loop) count[stallCause(stall)] = (count[stallCause(stall)] || 0) + 1;
  return Object.fromEntries(Object.entries(count).sort((a, b) => b[1] - a[1]));
}
// A snapshot half a minute late is a page that was frozen, not a wire.
const FROZEN_MS = 30000;
const relayCounts = ['received', 'sampled', 'first', 'paired', 'beats'];
const hundredths = n => Math.round(n * 100) / 100;
// Only the hosts offered by this server can be labels. Pairs can outnumber
// receipts in one window when the primary catches up after the boundary.
function readRelays(row, reports, hosts) {
  for (const host of hosts) {
    const r = reports[host];
    if (!r || !relayCounts.every(k => Number.isSafeInteger(r[k]) && r[k] >= 0 && r[k] <= 6000)) continue;
    if (r.first > r.received || r.sampled > r.received || r.beats > r.paired ||
        !Number.isFinite(r.maxLeadMs) || !Number.isFinite(r.leadMs) ||
        r.maxLeadMs < 0 || r.maxLeadMs > FROZEN_MS || r.leadMs < r.maxLeadMs ||
        r.leadMs > r.beats * r.maxLeadMs + 0.001) continue;
    (row.relays ??= {})[host] = {
      received: r.received, sampled: r.sampled, first: r.first, paired: r.paired, beats: r.beats,
      leadMs: hundredths(r.leadMs), maxLeadMs: hundredths(r.maxLeadMs),
    };
  }
}

// Sum comparisons and winning milliseconds before dividing. A relay sampling
// at 2 Hz should not weigh as much as a full-rate one in the same period.
export function relaySummary(rows) {
  const totals = {};
  for (const row of rows) {
    if (!row.relays) continue;
    for (const [host, r] of Object.entries(row.relays)) {
      const t = totals[host] ??= { received: 0, sampled: 0, first: 0, paired: 0, beats: 0, leadMs: 0, maxLeadMs: 0 };
      for (const k of relayCounts) t[k] += r[k];
      t.leadMs += r.leadMs;
      t.maxLeadMs = Math.max(t.maxLeadMs, r.maxLeadMs);
    }
  }
  for (const t of Object.values(totals)) {
    t.beatPct = t.paired ? hundredths(100 * t.beats / t.paired) : null;
    t.meanLeadMs = t.beats ? hundredths(t.leadMs / t.beats) : null;
    if (!t.beats) t.maxLeadMs = null;
    delete t.leadMs;
  }
  return totals;
}

const RTC_STATES = new Set(['idle', 'unsupported', 'requesting', 'negotiating', 'open', 'retry', 'fallback', 'closed']);
const RTC_REASONS = new Set(['ineligible', 'capacity', 'not-ready', 'cooldown', 'server', 'no-offer',
  'signaling', 'negotiation', 'answer', 'timeout', 'ice-failed', 'disconnected', 'peer-closed',
  'channel-error', 'channel-closed', 'send', 'no-feedback']);
export function wireRow(data, { at = Date.now(), session = '', revision = '', kind, raceHosts = [] } = {}) {
  if (!data || !Number.isFinite(data.ms) || data.ms < 1000 || data.ms > 60000 || data.lateMax > FROZEN_MS) return null;
  const row = { at, session, revision };
  if (WIRE_KINDS.includes(kind)) row.kind = kind;
  if (WIRE_ENDS.includes(data.ended)) row.ended = data.ended;
  if (data.route === 'direct' || data.route === 'edge') row.route = data.route;
  if (data.agent === 'other' && typeof data.engine === 'string' && /^[A-Za-z. ]{1,60}$/.test(data.engine)) row.engine = data.engine;
  for (const k of WIRE_NUMBERS) {
    const v = data[k];
    if (Number.isFinite(v) && v >= 0) row[k] = Math.min(600000, Math.round(v));
  }
  if (RTC_STATES.has(data.rtcState)) row.rtcState = data.rtcState;
  if (RTC_REASONS.has(data.rtcReason)) row.rtcReason = data.rtcReason;
  if (AGENTS.includes(data.agent)) row.agent = data.agent;
  if (data.relays) readRelays(row, data.relays, raceHosts);
  return row;
}

// Rows read together, per page (session): what a person at that screen lived
// through. `verdict` says which side the skips were on.
// `loop`: this process's own late clocks ({ at, gap }), so a snapshot that was
// late because the server sent it late is not put down to the wire. Late
// snapshots in a row that spans one are the server's (`lateServer`, as many
// as the clock missed and a few after). Late ones in a row where every other
// page was late too, with no late clock on record, came from something the
// pages share (`lateShared`): the server's turn running long under a busy
// room, or its line. Both are the wire's count, told apart.
const SHARED_MS = 2 * LATE_MS;
export function wireSummary(rows, loop = []) {
  const by = new Map();
  const others = (row) => {
    const near = new Map();
    for (const o of rows) {
      if (o.session === row.session || Math.abs(o.at - row.at) > 2500) continue;
      const had = near.get(o.session);
      if (!had || Math.abs(o.at - row.at) < Math.abs(had.at - row.at)) near.set(o.session, o);
    }
    return [...near.values()];
  };
  for (const row of rows) {
    let server = 0, shared = 0;
    if (row.wire > 0) {
      const from = row.at - (row.ms || 0) - 500;
      const missed = loop.reduce((n, l) => (l.at >= from && l.at <= row.at + 500 ? n + Math.ceil((l.gap * (row.hz || 60)) / 1000) + 6 : n), 0);
      server = Math.min(row.wire, missed);
      if (!server && row.late95 > SHARED_MS) {
        const beside = others(row);
        if (beside.length >= 2 && beside.every((o) => o.late95 > SHARED_MS)) shared = row.wire;
      }
    }
    const s = by.get(row.session) || { session: row.session, agent: row.agent, from: row.at, to: row.at, rows: 0, seconds: 0,
      ws: 0, late95: [], lateMax: 0, wire: 0, own: 0, server: 0, shared: 0, long: 0, frames: 0, udp: 0, first: 0, wsFirst: 0, lead: 0, stale: 0,
      bodiesIn: 0, fixes: 0, fixMaxCm: 0, fixUdp: 0, delay: 0, guessed: 0, srvSent: 0, srvDropped: 0, srvHeld: 0, rtt: [], rttUdp: [], srvRtt: [] };
    by.set(row.session, s);
    if (row.relays) (s.relayRows ??= []).push(row);
    if (row.ballFrames != null) {
      const ball = s.ball ??= ballStats();
      for (const k of ballTotals) ball[k] += row[k] || 0;
      for (const k of ballPeaks) ball[k] = Math.max(ball[k], row[k] || 0);
    }
    if (row.rtcState && (!s.rtc || row.at >= s.rtc.at)) s.rtc = row;
    s.server += server; s.shared += shared;
    if (row.kind) s.kind = row.kind;
    if (row.ended) s.ended = row.ended;
    if (row.route) s.route = row.route;
    if (row.engine) s.engine = row.engine;
    s.from = Math.min(s.from, row.at); s.to = Math.max(s.to, row.at); s.rows++; s.seconds += (row.ms || 0) / 1000;
    for (const k of ['ws', 'wire', 'own', 'long', 'frames', 'first', 'wsFirst', 'stale', 'bodiesIn', 'fixes', 'fixUdp', 'guessed', 'srvSent', 'srvDropped', 'srvHeld']) s[k] += row[k] || 0;
    for (const k of RECOVERY) if (Number.isFinite(row[k])) s[k] = (s[k] || 0) + row[k];
    s.lead += (row.lead || 0) * (row.first || 0);
    s.late95.push(row.late95 || 0);
    if (Number.isFinite(row.rtt)) s.rtt.push(row.rtt);
    if (Number.isFinite(row.rttUdp)) s.rttUdp.push(row.rttUdp);
    if (Number.isFinite(row.srvRtt)) s.srvRtt.push(row.srvRtt);
    s.lateMax = Math.max(s.lateMax, row.lateMax || 0); s.fixMaxCm = Math.max(s.fixMaxCm, row.fixMaxCm || 0); s.delay = Math.max(s.delay, row.delay || 0);
    if (row.udp) s.udp++;
  }
  const median = (a) => (a.length ? a.sort((x, y) => x - y)[Math.floor(a.length / 2)] : 0);
  return [...by.values()].map((s) => {
    const late = s.wire + s.own, minutes = Math.max(s.seconds / 60, 1 / 60);
    return {
      session: s.session, agent: s.agent, ...(s.kind && { kind: s.kind }), ...(s.ended && { after: s.ended }), ...(s.route && { route: s.route }), ...(s.engine && { engine: s.engine }), from: s.from, to: s.to, seconds: Math.round(s.seconds),
      snapshotsPerSecond: Math.round(s.ws / Math.max(1, s.seconds)), late95: median(s.late95), lateMax: s.lateMax,
      lateWire: s.wire, lateOwn: s.own, lateServer: s.server, lateShared: s.shared, longFramesPerSecond: +(s.long / Math.max(1, s.seconds)).toFixed(1),
      ...(s.rtc && { rtcState: s.rtc.rtcState, rtcReason: s.rtc.rtcReason,
        rtcAttempts: s.rtc.rtcAttempts, rtcOpens: s.rtc.rtcOpens }),
      ...(s.packedIn !== undefined && { packedIn: s.packedIn, bodiesIn: s.bodiesIn }),
      ...(s.repairs !== undefined && { repairs: s.repairs, backupSent: s.backupSent, backupReceived: s.backupReceived }),
      ...(s.relayRows && { relays: relaySummary(s.relayRows) }),
      lane: s.udp === s.rows ? 'open' : s.udp ? 'sometimes' : 'closed',
      udpFirst: s.first + s.wsFirst ? Math.round((100 * s.first) / (s.first + s.wsFirst)) : null, udpLead: s.first ? Math.round(s.lead / s.first) : null, udpStale: s.stale,
      fixesPerMinute: Math.round(s.fixes / minutes), fixMaxCm: s.fixMaxCm, fixByUdp: s.fixUdp,
      bodyDelayMax: s.delay, guessedFrames: s.guessed, srvSent: s.srvSent, srvDropped: s.srvDropped, srvHeld: s.srvHeld, rtt: median(s.rtt),
      ...(s.rttUdp.length && { rttUdp: median(s.rttUdp) }),
      // 📶 The server's own ping to the page, and what the page's frames add on top of it (never under zero: the two are sampled apart).
      ...(s.srvRtt.length && { srvRtt: median(s.srvRtt), rttOwn: Math.max(0, median(s.rtt) - median(s.srvRtt)) }),
      ...s.ball,
      verdict: !late ? 'clean' : s.own > s.wire * 2 ? 'this machine' : s.wire <= s.own * 2 ? 'both'
        : s.server * 2 > s.wire ? 'the server' : (s.server + s.shared) * 2 > s.wire ? 'every page at once' : 'the wire',
    };
  }).sort((a, b) => b.to - a.to);
}
