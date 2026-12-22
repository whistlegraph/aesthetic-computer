import test from 'node:test';
import assert from 'node:assert/strict';
import { WireWatch, wireRow, wireSummary, WIRE_REPORT_MS, stallCause, stallCauses, engineNames } from '../wire.mjs';
import { BodyTracks, bodyRows, bodyRowsFor, interpolate, BODY_ROWS } from '../net.mjs';
import { SeatClocks } from '../presentation.mjs';
import { watch, LINKS } from './netcode-watch.mjs';

const clock = () => { const c = { t: 0 }; c.now = () => c.t; return c; };

test('Raxball counts and peaks survive the panel, the five-second row and the page summary', () => {
  const w = new WireWatch(() => 0);
  w.ballPacket(true,false);
  w.ballPacket(true,true,46.8);
  w.ballPacket(false,false);
  w.ballFrame(.09,false,.1);
  w.ballKick('preview');
  assert.equal(w.tick(1000),null);
  const panel = w.reading();
  assert.equal(panel.ballPackets,2);
  assert.equal(panel.ballFast,1);
  assert.equal(panel.ballOld,1);
  assert.equal(panel.ballGapMs,47);
  assert.equal(panel.ballSkips,0);
  w.ballKick('confirmed',128.4);
  w.ballFrame(.25,true,0,370);
  w.ballFrame(.03,false,.153);
  const first = w.tick(WIRE_REPORT_MS);
  assert.equal(w.reading().ballFrames,2);
  assert.equal(first.ballFrames,3);
  assert.equal(first.ballConfirms,1);
  assert.equal(first.ballJumpCm,15);
  assert.equal(first.ballGapMs,370,'count silence even before another packet arrives');
  assert.equal(first.ballEchoMs,128);
  w.ballKick('preview');
  w.ballKick('rejected');
  w.ballFrame(.45,true,0);
  const second = w.tick(2*WIRE_REPORT_MS);
  const [visit] = wireSummary([first,second].map((r,i)=>wireRow(r,{session:'page',at:i*WIRE_REPORT_MS})));
  assert.deepEqual([visit.ballFrames,visit.ballPackets,visit.ballOld,visit.ballFast],[4,2,1,1]);
  assert.deepEqual([visit.ballSkips,visit.ballHolds,visit.ballPreviews,visit.ballConfirms,visit.ballRejects],[1,2,2,1,1]);
  assert.deepEqual([visit.ballAgeMs,visit.ballJumpCm,visit.ballGapMs,visit.ballEchoMs],[450,15,370,128]);
  w.socket(1,12000,60,false);
  assert.equal(w.tick(3*WIRE_REPORT_MS).ballFrames,undefined);
  assert.equal(w.reading().ballFrames,undefined);
});

test('ball reports only accept bounded numeric counters and keep old pages unchanged', () => {
  const row = wireRow({ms:5000,ballGapMs:Infinity,ballFrames:3.6,ballHolds:-2,ballAgeMs:'22',
    ballSkips:1e9,ballX:2,ballOwner:3,ballTrace:[1,2,3]});
  assert.deepEqual(Object.keys(row).filter(k=>k.startsWith('ball')).sort(),['ballFrames','ballSkips']);
  assert.equal(row.ballFrames,4);
  assert.equal(row.ballSkips,600000);
  assert.equal(wireSummary([wireRow({ms:5000,ballsIn:1})])[0].ballFrames,undefined);
});

test('a snapshot is late by how far it landed behind the earliest, and the late ones are put down to the wire or to this page', () => {
  const c = clock(), w = new WireWatch(c.now);
  for (let tick = 1; tick <= 120; tick++) {
    c.t = (tick * 1000) / 60 + 20 + (tick === 60 ? 70 : 0) + (tick === 90 ? 40 : 0);
    if (tick === 90) w.frame(48, 10, c.t - 5); // (a long frame just before it: this page held it)
    w.socket(tick, c.t, 60, false);
  }
  c.t = 6000;
  const row = w.tick(c.t);
  assert.equal(row.ws, 120);
  assert.equal(row.late50, 0);
  assert.equal(row.lateMax, 70);
  assert.equal(row.wire, 1, 'the 70 ms one was the wire');
  assert.equal(row.own, 1, 'the 40 ms one came with a long frame here');
});

test('full UDP snapshots and body updates race the actual socket once per tick', () => {
  const w = new WireWatch(() => 0);
  w.lane({ open: true });
  w.snapshot(1, 10, 60, true, true);
  w.datagram('bodies', 1, 15);
  w.snapshot(1, 30, 60, true, false);
  w.snapshot(2, 50, 60, true, false);
  w.snapshot(2, 51, 60, true, true);
  w.datagram('bodies', 3, 55);
  w.snapshot(3, 58, 60, true, true);
  w.snapshot(3, 70, 60, true, false);
  const row = w.tick(WIRE_REPORT_MS);
  assert.deepEqual([row.ws, row.quiet, row.snapsIn, row.bodiesIn], [3, 20, 3, 2]);
  assert.deepEqual([row.first, row.wsFirst, row.lead, row.stale], [2, 1, 18, 1]);
  w.snapshot(4, 5100, 60, false, true);
  const solo = w.tick(2 * WIRE_REPORT_MS);
  assert.deepEqual([solo.ws, solo.snapsIn, solo.first, solo.wsFirst], [0, 1, 0, 0]);
});

test('two landing together is a clump, and the longest silence is kept', () => {
  const c = clock(), w = new WireWatch(c.now);
  const at = [16, 33, 50, 150, 151, 152, 166];
  at.forEach((t, i) => w.socket(i + 1, t, 60, false));
  c.t = WIRE_REPORT_MS;
  const row = w.tick(c.t);
  assert.equal(row.clump, 2);
  assert.equal(row.quiet, 100);
});

test('the datagram lane is credited with the others\' ticks it brought first, by how much, and blamed for the ones it brought after', () => {
  const c = clock(), w = new WireWatch(c.now);
  w.lane({ open: true, sent: 10 });
  for (let tick = 1; tick <= 10; tick++) {
    const at = tick * 16;
    if (tick <= 6) w.datagram('bodies', tick, at - 12); // 12 ms ahead
    w.socket(tick, at, 60, true);
    if (tick === 8) w.datagram('bodies', tick, at + 3); // after the socket: no use
  }
  w.datagram('fix', 11); w.datagram('ball');
  w.lane({ open: true, sent: 70 });
  c.t = WIRE_REPORT_MS;
  const row = w.tick(c.t);
  assert.equal(row.first, 6);
  assert.equal(row.wsFirst, 4);
  assert.equal(row.lead, 12);
  assert.equal(row.stale, 1);
  assert.equal(row.bodiesIn, 7);
  assert.equal(row.fixIn, 1);
  assert.equal(row.ballsIn, 1);
  assert.equal(row.up, 70, 'the commands sent up the lane since the window began');
  assert.equal(row.udp, 1);
  w.lane({ open: true, sent: 4 }); // (a new socket, a new lane)
  c.t = 2 * WIRE_REPORT_MS;
  w.socket(400, c.t, 60, false);
  assert.equal(w.tick(c.t).up, 4);
});

test('corrections and the others\' delay are summed; the panel reads each second and a row goes every five', () => {
  const c = clock(), w = new WireWatch(c.now);
  w.fix(0.01, 'ws'); w.fix(0.05, 'udp');
  w.body(6, false); w.body(9, true);
  c.t = 1000;
  assert.equal(w.tick(c.t), null, 'no row before five seconds');
  const shown = w.reading();
  assert.equal(shown.fixes, 2); assert.equal(shown.fixCm, 3); assert.equal(shown.fixMaxCm, 5); assert.equal(shown.fixUdp, 1);
  assert.equal(shown.delay, 150); assert.equal(shown.guessed, 1);
  c.t = 1500;
  w.tick(c.t);
  assert.equal(w.reading().fixes, 2, 'the panel holds its second until the next is whole');
  c.t = 2000;
  w.tick(c.t);
  assert.equal(w.reading().fixes, 0);
  c.t = WIRE_REPORT_MS;
  assert.equal(w.tick(c.t), null, 'nothing heard: nothing to say');
});

test('the server keeps a row\'s known numbers only', () => {
  assert.equal(wireRow({ ms: 10 }), null);
  assert.equal(wireRow({ ms: 900000 }), null);
  const row = wireRow({ ms: 5000, ws: 300, late95: 12.6, handle: '@jeffrey', room: 'origin', wire: -1, agent: 'app', up: 1e12 }, { at: 1, session: 'abc', revision: 'r' });
  assert.deepEqual(row, { at: 1, session: 'abc', revision: 'r', ms: 5000, ws: 300, late95: 13, up: 600000, agent: 'app' });
});

test('a page\'s rows read together say which side its skips were on', () => {
  const base = { ms: 5000, ws: 300, frames: 300, late95: 10, lateMax: 40, udp: 1 };
  const [page] = wireSummary([{ ...base, at: 1, session: 'a', own: 9, wire: 1, long: 15 }, { ...base, at: 2, session: 'a', own: 6, wire: 0, long: 15, first: 30, wsFirst: 10, lead: 8 }]);
  assert.equal(page.verdict, 'this machine');
  assert.equal(page.seconds, 10);
  assert.equal(page.snapshotsPerSecond, 60);
  assert.equal(page.longFramesPerSecond, 3);
  assert.equal(page.udpFirst, 75);
  assert.equal(page.udpLead, 8);
  assert.equal(page.lane, 'open');
  assert.equal(wireSummary([{ ...base, at: 1, session: 'b', own: 0, wire: 7 }])[0].verdict, 'the wire');
  assert.equal(wireSummary([{ ...base, at: 1, session: 'c' }])[0].verdict, 'clean');
});

const body = (x, extra = {}) => ({ x, y: 1.7, z: 0, vx: 1, vy: 0, vz: 0, yaw: 90, pitch: 0, crouchT: 0, onGround: true, alive: true, life: 1, health: 100, held: 'smg', ...extra });
const snap = (tick, players, moves = players.map(() => tick)) => ({ tick, players, moves });

test('a datagram carries a body on, the socket\'s word for the same tick replaces it, and an older one is dropped', () => {
  const tracks = new BodyTracks();
  tracks.snapshot(snap(10, [body(0), body(5)]), 0);
  assert.equal(tracks.track(0), undefined, 'this page\'s own body has no track here');
  const rows = bodyRows(snap(11, [body(0.1), body(5.1)]));
  assert.deepEqual(tracks.datagram(11, rows, 0), [[1, 11]]);
  const t = tracks.track(1);
  assert.equal(t.at(-1).players[1].x, 5.1);
  assert.equal(t.at(-1).players[1].held, 'smg', 'the rest of the body is the newest the socket said');
  assert.deepEqual(tracks.datagram(11, rows, 0), [], 'a tick it already has');
  assert.deepEqual(tracks.datagram(9, rows, 0), [], 'an older tick');
  tracks.snapshot(snap(11, [body(0.1), body(5.1, { held: 'rail' })]), 0);
  assert.equal(t.length, 2);
  assert.equal(t.at(-1).datagram, undefined, 'the socket\'s word replaced the datagram\'s');
  assert.equal(t.at(-1).players[1].held, 'rail');
  // Datagrams run ahead; the socket's older ticks still go in, in order.
  tracks.datagram(13, bodyRows(snap(13, [body(0), body(5.3)])), 0);
  tracks.snapshot(snap(12, [body(0), body(5.2)]), 0);
  assert.deepEqual(t.map((e) => e.tick), [10, 11, 12, 13]);
  assert.equal(interpolate(t, 12.5, 1, 0, true).x, 5.25);
  // A body that left goes with its track.
  tracks.snapshot(snap(14, [body(0), null]), 0);
  assert.equal(tracks.track(1), undefined);
});

test('rows that are not rows are dropped, and a body is new to a page by the socket only', () => {
  const tracks = new BodyTracks();
  assert.deepEqual(tracks.datagram(5, [[1, 5, 0, 0, 0, 0, 0, 0, 0, 0, 0, 3, 1]], -1), [], 'no track yet');
  tracks.snapshot(snap(4, [null, body(0)]), -1);
  assert.deepEqual(tracks.datagram(5, [[1, 5, 'x', 0, 0, 0, 0, 0, 0, 0, 0, 3, 1], [99, 5, 0, 0, 0, 0, 0, 0, 0, 0, 0, 3, 1], [1, 5]], -1), []);
  assert.deepEqual(tracks.datagram(5, 'nope', -1), []);
  const [[seat]] = tracks.datagram(5, [[1, 5, 1, 1.7, 0, 0, 0, 0, 0, 0, 0, 2, 2]], -1);
  const p = tracks.track(seat).at(-1).players[1];
  assert.equal(p.onGround, false); assert.equal(p.alive, true); assert.equal(p.life, 2);
});

test('the rows a viewer is sent: never its own body, and only the nearest few', () => {
  const players = Array.from({ length: 12 }, (_, i) => body(i * 10));
  const rows = bodyRows(snap(1, players));
  assert.equal(rows[3][2], 30);
  const near = bodyRowsFor(rows, 0, players[0]);
  assert.equal(near.length, BODY_ROWS);
  assert.ok(!near.some((r) => r[0] === 0));
  assert.deepEqual(near.map((r) => r[0]).sort((a, b) => a - b), [1, 2, 3, 4, 5, 6, 7, 8]);
  assert.ok(JSON.stringify({ epoch: 9, room: 'origin', tick: 123456, bodies: near }).length < 700, 'within a datagram');
});

test('a step the datagram already brought does not start a body\'s clock again; a new body in the seat does', () => {
  const bodies = new SeatClocks();
  for (let step = 100; step < 130; step++) bodies.hear(0, step, step * 16);
  const before = bodies.sample(0, 2100).tick;
  bodies.receive([125], [body(0)], 2110); // (the socket, behind)
  assert.ok(bodies.sample(0, 2120).tick >= before, 'not counted again from nothing');
  bodies.receive([2], [body(0)], 2130);
  assert.ok(bodies.sample(0, 2140).tick <= 2, 'a new body counts from nothing');
});

test('over a link that loses on the way down, the datagrams bring the others nearer to now and never rougher', () => {
  for (const [name, up, down] of LINKS) {
    const socket = watch({ up, down, own: true }), both = watch({ up, down, own: true, datagrams: true });
    assert.equal(both.stops, 0, `${name}: no frame stands still`);
    assert.ok(both.walk < 0.15 && both.aim < 0.12, `${name}: walk ${both.walk} aim ${both.aim}`);
    assert.ok(both.behind <= socket.behind + 10, `${name}: ${both.behind} ms behind against ${socket.behind}`);
  }
  const [, up, down] = LINKS.find(([name]) => name === 'wifi, losing downlink');
  const socket = watch({ up, down, own: true }), both = watch({ up, down, own: true, datagrams: true });
  assert.ok(both.behind < socket.behind - 30, `${both.behind} against ${socket.behind}`);
});

test('a hidden page’s lateness is let go, and a frozen page’s row is refused', () => {
  let now = 0;
  const watch = new WireWatch(() => now);
  for (let tick = 0; tick < 60; tick++) { now = tick * 1000 / 60; watch.socket(tick, now, 60, false); }
  now = 200000; watch.socket(61, now, 60, false); // (the browser held this one back three minutes)
  watch.rest();
  for (let tick = 12000; tick < 12300; tick++) { now = 200000 + (tick - 12000) * 1000 / 60; watch.socket(tick, now, 60, false); }
  const row = watch.tick(now + 100);
  assert.equal(row.ws, 300);
  assert.ok(row.lateMax < 5, 'the grid was found again: ' + row.lateMax);
  assert.equal(wireRow({ ms: 5000, ws: 300, lateMax: 207000 }), null);
  assert.equal(wireRow({ ms: 5000, ws: 300, lateMax: 900 }).lateMax, 900);
});

test('a row says what sort of page it came from, from a fixed list', () => {
  assert.equal(wireRow({ ms: 5000 }, { kind: 'ff1' }).kind, 'ff1');
  assert.equal(wireRow({ ms: 5000 }, { kind: '@someone' }).kind, undefined);
  const [page] = wireSummary([wireRow({ ms: 5000, ws: 300 }, { at: 1, session: 'a', kind: 'watch' })]);
  assert.equal(page.kind, 'watch');
});

test('late snapshots the server sent late are the server’s, and those every page had are told apart from one page’s wire', () => {
  const row = (session, at, late95, wire, own = 0) => wireRow({ ms: 5000, ws: 300, late95, lateMax: late95 * 2, wire, own }, { at, session });
  // The server's clock came 300 ms late at 9 s: three pages each have twenty late snapshots in that row.
  const stalled = wireSummary(['a', 'b', 'c'].map((s) => row(s, 10000, 180, 20)), [{ at: 9000, gap: 300 }]);
  assert.deepEqual(stalled.map((p) => [p.lateServer, p.verdict]), Array(3).fill([20, 'the server']));
  // (a late clock accounts for the ticks it missed and a few after, not a whole bad row)
  assert.equal(wireSummary([row('a', 10000, 180, 200)], [{ at: 9000, gap: 100 }])[0].lateServer, 12);
  // No late clock on record, and all three were late together.
  const together = wireSummary(['a', 'b', 'c'].map((s) => row(s, 10000, 90, 40)));
  assert.deepEqual(together.map((p) => [p.lateServer, p.lateShared, p.verdict]), Array(3).fill([0, 40, 'every page at once']));
  // One page late while the others were on time: its own wire.
  const alone = wireSummary([row('a', 10000, 200, 60), row('b', 10000, 20, 2), row('c', 10000, 20, 2)]);
  assert.deepEqual(alone.find((p) => p.session === 'a').verdict, 'the wire');
  assert.equal(alone.find((p) => p.session === 'a').lateShared, 0);
  // Two pages are not enough to say "every page".
  assert.equal(wireSummary([row('a', 10000, 90, 40), row('b', 10000, 90, 40)])[0].verdict, 'the wire');
  // A page's own long frames still come first.
  assert.equal(wireSummary([row('a', 10000, 90, 4, 40)], [{ at: 9000, gap: 300 }])[0].verdict, 'this machine');
});

test('a row can say how the page’s last connection ended, from a fixed list', () => {
  const route = wireRow({ ms:5000, route:'edge', ended:'rerouted' });
  const [after] = wireSummary([route]);
  assert.equal(after.route,'edge');
  assert.equal(after.after,'rerouted');
  assert.equal(wireRow({ms:5000, route:'private.host'}).route,undefined);
  assert.equal(wireRow({ ms: 5000, ended: 'timed-out' }).ended, 'timed-out');
  assert.equal(wireRow({ ms: 5000, ended: 'because @someone left' }).ended, undefined);
  const pages = wireSummary([wireRow({ ms: 5000, ws: 300, ended: 'restart' }, { at: 1, session: 'a' }), wireRow({ ms: 5000, ws: 300 }, { at: 5001, session: 'a' })]);
  assert.equal(pages[0].after, 'restart');
});

test('a stop of the server’s is named by what filled half of it', () => {
  assert.equal(stallCause({ gap: 300, own: 2, held: 'join', heldMs: 280 }), 'join');
  assert.equal(stallCause({ gap: 300, own: 2, held: 'word:account', heldMs: 20, gc: 190 }), 'collection');
  assert.equal(stallCause({ gap: 120, own: 100, ticks: 7, step: 80, send: 15 }), 'the world’s step');
  assert.equal(stallCause({ gap: 120, own: 100, ticks: 7, step: 20, send: 75 }), 'snapshots and sends');
  assert.equal(stallCause({ gap: 120, own: 100 }), 'the turn before'); // (a record from before the parts were counted)
  assert.equal(stallCause({ gap: 400, own: 3 }), 'off the record');
  assert.equal(stallCause({ gap: 300, cpu: 40, own: 250, ticks: 9, step: 120, send: 90 }), 'starved'); // (the turn was long by the clock, and the process barely ran)
  assert.equal(stallCause({ gap: 300, cpu: 280, own: 250, ticks: 9, step: 120, send: 90 }), 'the world’s step');
  assert.deepEqual(stallCauses([{ gap: 300, held: 'join', heldMs: 280 }, { gap: 400, own: 3 }, { gap: 200, held: 'join', heldMs: 150 }]), { join: 2, 'off the record': 1 });
});

test('a browser no family names says what it is made of, by product names alone', () => {
  const inApp = 'Mozilla/5.0 (iPhone; CPU iPhone OS 26_1 like Mac OS X) AppleWebKit/605.1.15 (KHTML, like Gecko) Mobile/15E148 Instagram 400.0.0.1 (iPhone16,2; en_US)';
  assert.equal(engineNames(inApp), 'Mozilla AppleWebKit Mobile');
  assert.equal(engineNames('node'), '');
  assert.equal(wireRow({ ms: 5000, agent: 'other', engine: engineNames(inApp) }).engine, 'Mozilla AppleWebKit Mobile');
  assert.equal(wireRow({ ms: 5000, agent: 'chrome', engine: 'Mozilla Chrome' }).engine, undefined); // (a known family needs no more said)
  assert.equal(wireRow({ ms: 5000, agent: 'other', engine: 'Mozilla/5.0 (iPhone16,2; private)' }).engine, undefined);
  assert.equal(wireSummary([wireRow({ ms: 5000, ws: 300, agent: 'other', engine: 'Mozilla AppleWebKit Mobile' }, { at: 1, session: 'a' })])[0].engine, 'Mozilla AppleWebKit Mobile');
});
