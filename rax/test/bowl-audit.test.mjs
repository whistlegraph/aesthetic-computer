// 🔎 The audit of a bowl (bowl-audit.mjs): it counts what is called from outside, finds what
// was written straight in, leaves the bowl doing what it did, and comes off whole.
import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { STAGE, STAGE_HALF, roofBoxes } from '../world.mjs';
import { auditBowl } from '../bowl-audit.mjs';

function bowl() {
  const m = new Match();
  let a = 1;
  m.random = () => ((a = (Math.imul(a, 1664525) + 1013904223) >>> 0) / 4294967296);
  m.now = () => Date.UTC(2026, 11, 24) + m.tick * 1000 / 60;
  m.half = STAGE_HALF; m.setStageScheme('practice'); m.setWalls(roofBoxes(STAGE_HALF, STAGE));
  m.join(); m.join();
  m.phase = 'playing';
  return m;
}
const play = (m, ticks, between) => { for (let i = 0; i < ticks; i++) { const seq = m.tick + 1; m.input(0, [{ seq, yaw: seq % 360, pitch: 0, fwd: 1, right: 0, buttons: seq % 40 < 4 ? 1 : 0 }]); between?.(m); m.step(); } };

test('calls from outside are counted and a hand straight in is found', () => {
  const m = bowl(), audit = auditBowl(m, { every: 1, fields: ['seats'], slow: Infinity, most: Infinity });
  play(m, 120, (m) => { m.watchers = []; if (m.tick % 30 === 5) m.seats[1].player.health = 50 + m.tick; });
  const r = audit.report();
  assert.equal(r.ticks, 120);
  assert.equal(r.calls.step.times, 120);
  assert.equal(r.calls.input.times, 120);
  assert.ok(r.calls.input.bytes > 40);
  // (The list set afresh every tick says the same each time; the health does not.)
  assert.equal(r.writes.watchers.same, r.writes.watchers.times);
  assert.ok(r.writes.watchers.share > .9);
  assert.equal(r.writes['seats[].player.health'].times, 4);
  assert.equal(r.writes['seats[].player.health'].same, 0);
  // What the bowl's own methods changed is not the server's hand.
  assert.equal(Object.keys(r.writes).some((path) => /queue|\.x$|\.ack$/.test(path)), false);
  audit.stop();
});

test('an audited bowl plays as an unaudited one, and comes off whole', () => {
  const plain = bowl(), seen = bowl(), proto = Object.getPrototypeOf(seen);
  const audit = auditBowl(seen, { every: 3, slow: Infinity, most: Infinity });
  play(plain, 200); play(seen, 200);
  assert.equal(JSON.stringify(seen.snapshot()), JSON.stringify(plain.snapshot()));
  audit.stop();
  assert.equal(Object.getPrototypeOf(seen), proto);
  play(plain, 50); play(seen, 50);
  assert.equal(JSON.stringify(seen.snapshot()), JSON.stringify(plain.snapshot()));
  assert.equal(audit.report().calls.step.times, 200);
});

test('what hangs on the bowl and holds a socket is the server\'s, not the bowl', async () => {
  const { EventEmitter } = await import('node:events');
  const m = bowl();
  m.guestSessions = new Map([['a', { ws: new EventEmitter() }]]);
  const audit = auditBowl(m, { every: 1, fields: ['guestSessions'], slow: Infinity, most: Infinity });
  play(m, 5);
  assert.match(audit.report().outside.guestSessions.why, /holds a/);
  audit.stop();
});

test('an audit that costs too much ends itself, and a thing too slow to note is left out', () => {
  // (No time at all is allowed: the first noting of a field puts it outside, and the audit trips.)
  const slow = bowl(), a = auditBowl(slow, { every: 1, fields: ['seats'], slow: 0, most: Infinity });
  play(slow, 6);
  assert.match(a.report().outside.seats.why, /too slow/);
  a.stop();
  const m = bowl(), plain = bowl(), b = auditBowl(m, { every: 1, most: 0 });
  play(m, 40); play(plain, 40);
  const r = b.report();
  assert.match(r.tripped, /of five seconds/);
  assert.ok(r.walksATick < .2, 'no noting after it tripped');
  assert.equal(JSON.stringify(m.snapshot()), JSON.stringify(plain.snapshot()));
  b.stop();
});
