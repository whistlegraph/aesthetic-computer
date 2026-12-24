// 📼 A bowl on tape and the shadow that plays it (tape.mjs): a second bowl given the
// tape comes to what the first came to, says what it was not given, and says where it parted.
import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { Match } from '../match.mjs';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, STAGE, STAGE_HALF, roofBoxes } from '../world.mjs';
import { recordBowl, Shadow, bowlDigest } from '../tape.mjs';

// A bowl taped from its birth, set up and played as a server would: through what the recorder gave back.
function taped(options = {}) {
  const tape = [], rec = recordBowl(new Match(), { seed: 7, most: Infinity, write: (line) => tape.push(line), ...options }), m = rec.match;
  m.half = STAGE_HALF; m.setStageScheme('practice'); m.setWalls(roofBoxes(STAGE_HALF, STAGE));
  m.join(); m.join(); m.join();
  m.phase = 'playing';
  return { m, rec, tape };
}
const hands = (m, seat) => { const seq = m.tick + 1; m.input(seat, [{ seq, yaw: (seq * (seat + 1)) % 360, pitch: 4, fwd: Math.sin(seq / 30 + seat), right: Math.cos(seq / 45), buttons: seq % 70 < 5 ? 1 : 0, fire: seq % 40 === seat }]); };
function play(m, ticks, between) {
  for (let i = 0; i < ticks; i++) { for (let seat = 0; seat < 3; seat++) hands(m, seat); between?.(m); m.step(); m.snapshot(); }
}
const shadowOf = (tape) => { const shadow = new Shadow(new Match()); for (const line of tape) shadow.feed(line); return shadow; };

test('a shadow fed the tape comes to what the live bowl came to', () => {
  const { m, rec, tape } = taped();
  let actions = 0;
  m.onAction = () => { actions++; };
  play(m, 400, (m) => {
    m.watchers = [0, 1]; m.roofBound = 40; // (set every tick, as the server's loop does)
    if (m.tick === 90) m.weather = { snow: 1, wind: [0.2, 0, -0.1] };
    if (m.tick === 120) m.seats[1].link = { rtt: 84.25, jitter: 3.5 };
    if (m.tick === 150) m.deaths.push({ seat: 2, at: m.tick }); // (the server's hand inside a list of the bowl's)
    if (m.tick === 151) m.deaths.length = 0;
  });
  const shadow = shadowOf(tape), r = shadow.report();
  assert.ok(r.checks >= 6);
  assert.equal(r.same, r.checks, JSON.stringify(r.parted));
  assert.deepEqual([r.errors, r.strays, r.missed, r.unfed], [{}, {}, {}, []]);
  assert.equal(shadow.match.tick, 400);
  assert.deepEqual(shadow.match.seats[1].link, { rtt: 84.25, jitter: 3.5 });
  assert.equal(shadow.match.roofBound, 40);
  assert.equal(JSON.stringify(bowlDigest(shadow.match)), JSON.stringify(bowlDigest(m)));
  // (All of it, save the clock's reading at the asking: this one is asked after the tape's last line.)
  const whole = (match) => JSON.stringify({ ...match.snapshot(), epoch: 0 });
  assert.equal(whole(shadow.match), whole(m));
  // A field set to what it already is says nothing: roofBound is on the tape once.
  assert.equal(tape.join('\n').split('"roofBound"').length - 1, 1);
  assert.ok(rec.stats.ms / rec.stats.ticks < 2, 'the recorder is a small part of a tick');
});

test('a thing with methods of its own is reached through the tape, and the server still has the thing', () => {
  const { m, rec, tape } = taped();
  let assigned = 0;
  const ball = { active: false, playing: () => false, assign() { assigned++; }, reset() {}, resume() {}, open: () => false, flight: () => null, panels: { phase: 'idle' } };
  m.bowlBall = ball;
  play(m, 60);
  ball.active = true; // (the game starts: the bowl reads it off the thing at its next step)
  m.bowlBall.panels = { phase: 'play' }; // the server, through the bowl, to the thing itself
  assert.equal(ball.panels.phase, 'play');
  play(m, 120);
  assert.ok(rec.stats.reads > 100);
  assert.ok(assigned > 0 && rec.stats.asked.get('bowlBall.assign') === assigned);
  assert.equal(tape.join('\n').split('"r","bowlBall.active"').length - 1, 2, 'a reading is written when it changes');
  const r = shadowOf(tape).report();
  assert.equal(r.same, r.checks, JSON.stringify(r.parted));
  assert.deepEqual([r.errors, r.strays, r.missed], [{}, {}, {}]);
});

test('what cannot be sent is said to be missing, and a shadow not told something says where it parted', () => {
  const { m, tape } = taped();
  m.ledger = Array.from({ length: 3000 }, (_, i) => ({ i, note: 'a row of a store' }));
  play(m, 240);
  assert.deepEqual(shadowOf(tape).report().unfed, ['ledger']);
  // The same tape with seat 1's hands left out after tick 100.
  let tick = 0;
  const cut = tape.map((line) => JSON.stringify(JSON.parse(line).filter((r) => { if (r[0] === 'c' && r[1] === 'step') tick++; return !(tick >= 100 && r[0] === 'c' && r[1] === 'input' && r[2][0] === 1); })));
  const r = shadowOf(cut).report();
  assert.equal(r.parted.tick, 120);
  assert.ok(r.parted.what.includes('body 1'));
  assert.ok(r.worstCm > 20);
  assert.ok(r.same >= 1 && r.same < r.checks);
});

test('a recorder that costs too much ends itself and the bowl plays on', () => {
  const { m, rec, tape } = taped({ most: 0 });
  assert.match(rec.stats.ended, /of five seconds/);
  assert.equal(JSON.parse(tape.at(-1)).at(-1)[0], 'x');
  const lines = tape.length, at = m.tick;
  play(m, 30);
  assert.equal(m.tick, at + 30);
  assert.equal(tape.length, lines);
  assert.equal(m.now, Date.now);
  assert.equal(shadowOf(tape).report().ended, rec.stats.ended);
});

test('a server\'s bowl, taped from its birth and played over sockets, is the shadow\'s bowl', async () => {
  const tape = [];
  const app = createRaxServer({ guests: true, oneRoom: true, listHandles: async () => [], movementRTC: false, stateDir: undefined, bowlTape: { most: Infinity, write: (line) => tape.push(line) } });
  await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  const sockets = [];
  try {
    for (let i = 0; i < 3; i++) {
      const ws = new WebSocket(`ws://127.0.0.1:${app.server.address().port}/play?room=${STAGE}&protocol=${PROTOCOL}&watch=0`);
      let seat = -1, seq = 0;
      sockets.push(ws);
      ws.on('message', (raw) => {
        const d = JSON.parse(raw);
        if (d.type === 'welcome' || d.type === 'role') seat = d.seat;
        if (d.type !== 'snapshot' || seat < 0) return;
        seq++;
        ws.send(JSON.stringify({ type: 'input', in: STAGE, commands: [{ seq, fwd: Math.sin(seq / 40), right: Math.cos(seq / 55), yaw: (seq + i * 120) % 360, pitch: 12, buttons: seq % 90 < 6 ? 1 : 0, use: seq % 150 === 1, fire: seq % 50 === 1 }] }));
      });
      await once(ws, 'open');
    }
    await delay(5000);
    const live = app.rooms.get(STAGE).match, stats = app.taping().stats;
    assert.equal(stats.ended, null);
    assert.ok(stats.calls > 600 && stats.writes > 100 && stats.asks > 0);
    const shadow = shadowOf(tape), r = shadow.report();
    assert.ok(r.checks >= 3, `only ${r.checks} checks`);
    assert.equal(r.same, r.checks, JSON.stringify(r.partedAt.slice(0, 2)));
    assert.deepEqual([r.errors, r.strays, r.missed, r.unfed], [{}, {}, {}, []]);
    assert.ok(live.tick - shadow.match.tick <= 2);
  } finally {
    for (const ws of sockets) ws.close();
    await app.close();
  }
});

// 👥 The whole way: a server whose keeper names a box, the tape over a socket to the box, the box's report.
test('a shadow box named by the keeper is sent the bowl from its next birth, and takes it up again after a dropped socket', async () => {
  const { createShadowBox } = await import('../shadow-box.mjs');
  const box = createShadowBox();
  box.server.listen(0, '127.0.0.1'); await once(box.server, 'listening');
  const boxAt = `127.0.0.1:${box.server.address().port}`;
  const app = createRaxServer({ guests: true, oneRoom: true, listHandles: async () => ['jeffrey'], movementRTC: false, stateDir: undefined, verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
  await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  const at = `127.0.0.1:${app.server.address().port}`;
  const keeper = async (query, token = 'jeffrey') => { const r = await fetch(`http://${at}/bowl-shadow${query}`, { headers: { authorization: `Bearer ${token}` } }); return [r.status, await r.json()]; };
  const sockets = [];
  const body = async (i) => {
    const ws = new WebSocket(`ws://${at}/play?room=${STAGE}&protocol=${PROTOCOL}&watch=0`);
    let seat = -1, seq = 0;
    sockets.push(ws);
    ws.on('message', (raw) => {
      const d = JSON.parse(raw);
      if (d.type === 'welcome' || d.type === 'role') seat = d.seat;
      if (d.type !== 'snapshot' || seat < 0 || ws.readyState !== 1) return;
      seq++;
      ws.send(JSON.stringify({ type: 'input', in: STAGE, commands: [{ seq, fwd: Math.sin(seq / 40), right: Math.cos(seq / 55), yaw: (seq + i * 120) % 360, pitch: 12, buttons: seq % 90 < 6 ? 1 : 0, fire: seq % 50 === 1 }] }));
    });
    await once(ws, 'open');
  };
  try {
    assert.equal((await keeper('?to=ws://x/rax/shadow/tape', 'somebody'))[0], 403);
    assert.equal((await keeper('?to=ws://x/elsewhere'))[0], 400);
    const [status, named] = await keeper(`?to=ws://${boxAt}/rax/shadow/tape`);
    assert.equal(status, 200);
    assert.equal(named.born, false);
    assert.equal(named.tape, null);
    await body(0); await body(1);
    await delay(2500);
    // The socket to the box drops; the link takes up where the box says it is.
    for (const ws of box.server._wss?.clients ?? []) ws.terminate();
    await delay(3000);
    const [, going] = await keeper('');
    assert.equal(going.tape.ended, null);
    assert.equal(going.link.lost, null);
    assert.ok(going.link.lines > 200 && going.link.held < 120, JSON.stringify(going.link));
    const r = box.report();
    assert.equal(r.born, going.link.born);
    assert.ok(r.checks >= 3 && r.same === r.checks, JSON.stringify([r.checks, r.same, r.partedAt?.slice(0, 2)]));
    assert.deepEqual([r.errors, r.strays, r.missed, r.bad], [{}, {}, {}, 0]);
    assert.ok(going.link.lines - r.have < 60, 'the box is within a second of the bowl');
    assert.equal((await (await fetch(`http://${boxAt}/rax/shadow`)).json()).born, r.born);
    // Turned off: the tape ends, and the bowl plays on.
    const [, off] = await keeper('?to=off');
    assert.equal(off.to, null);
    const tick = app.rooms.get(STAGE).match.tick;
    await delay(400);
    assert.ok(app.rooms.get(STAGE).match.tick > tick + 10);
  } finally {
    for (const ws of sockets) ws.close();
    await app.close(); await box.close();
  }
});
