// 🍝 Pool noodles: the foam, what a wave brings, and a bop (noodle.mjs, match.mjs).
import test from 'node:test';
import assert from 'node:assert/strict';
import { NOODLE, FOAM, NOODLE_COLORS, waveNoodles, noodleReaches, swingPose, newNoodle, stepNoodle, whackNoodle, looseNoodle, paintNoodle } from '../noodle.mjs';
import { Match } from '../match.mjs';
import { ScoreStore } from '../scores.mjs';
import { SEA_PERIOD } from '../bowl-ship.mjs';
import { HZ } from '../world.mjs';

const lengthOf = (p) => p.slice(1).reduce((sum, q, i) => sum + Math.hypot(q[0] - p[i][0], q[1] - p[i][1], q[2] - p[i][2]), 0);
const settle = (n, root, dir, seconds = 5) => { for (let k = 0; k < seconds * 60; k++) stepNoodle(n, root, dir, 1 / 60); return n; };

test('held level, foam sags a little and never stretches', () => {
  const n = settle(newNoodle([0, 1, 0], [0, 0, 1]), [0, 1, 0], [0, 0, 1]);
  const droop = 1 - n.p.at(-1)[1];
  assert.ok(droop > 0.05 && droop < 0.25, `the tip hangs ${droop.toFixed(3)} m under the grip`);
  assert.ok(Math.abs(lengthOf(n.p) - NOODLE.length) < 1e-6);
  assert.deepEqual(n.p[0], [0, 1, 0], 'the grip is the hand\'s');
});

test('a blow shivers the foam and the shiver dies inside a second', () => {
  const n = settle(newNoodle([0, 1, 0], [0, 0, 1]), [0, 1, 0], [0, 0, 1]), rest = n.p.at(-1)[1];
  whackNoodle(n, [0, 6, 0]);
  let most = 0, crossings = 0, was = 0;
  for (let k = 0; k < 60; k++) {
    stepNoodle(n, [0, 1, 0], [0, 0, 1], 1 / 60);
    const off = n.p.at(-1)[1] - rest;
    most = Math.max(most, Math.abs(off));
    if (off * was < 0) crossings++;
    if (off) was = off;
  }
  assert.ok(most > 0.15, 'it moved');
  assert.ok(crossings >= 2, 'it went past rest and came back');
  assert.ok(Math.abs(n.p.at(-1)[1] - rest) < 0.03, 'and is still again');
});

test('the foam is the same at any frame rate, bows without folding and stays above the ground', () => {
  const dirOf = (yaw, pitch) => { const y = (yaw * Math.PI) / 180, p = (pitch * Math.PI) / 180; return [Math.sin(y) * Math.cos(p), Math.sin(p), Math.cos(y) * Math.cos(p)]; };
  const swing = (fps, ground = null) => {
    const n = settle(newNoodle([0, 1, 0], dirOf(14, 38)), [0, 1, 0], dirOf(14, 38), 2);
    let bent = 0;
    for (let k = 0; k < fps * 0.6; k++) {
      const pose = swingPose(k / fps), dir = dirOf(pose.yaw, pose.pitch);
      stepNoodle(n, [0, 1, 0], dir, 1 / fps, ground === null ? null : () => ground);
      const tip = n.p.at(-1).map((v, a) => v - [0, 1, 0][a]), far = Math.hypot(...tip);
      bent = Math.max(bent, Math.acos(Math.min(1, (tip[0] * dir[0] + tip[1] * dir[1] + tip[2] * dir[2]) / far)));
      if (ground !== null) for (const q of n.p.slice(2)) assert.ok(q[1] >= ground + NOODLE.radius - 1e-9, 'out of the ground');
      else for (let i = 2; i < n.p.length; i++) { // (against the ground it bends as far as the ground makes it)
        const u = n.p[i - 1].map((v, a) => v - n.p[i - 2][a]), w = n.p[i].map((v, a) => v - n.p[i - 1][a]);
        assert.ok((u[0] * w[0] + u[1] * w[1] + u[2] * w[2]) / (Math.hypot(...u) * Math.hypot(...w)) > FOAM.kink - 0.02, 'no joint folds');
      }
    }
    return { bent, tip: n.p.at(-1) };
  };
  const slow = swing(30), fast = swing(120);
  swing(60, 0.4);
  assert.ok(slow.bent > 0.15 && slow.bent < 1, `it lags the hand by ${slow.bent.toFixed(2)} rad at most`);
  assert.ok(Math.hypot(...slow.tip.map((v, a) => v - fast.tip[a])) < 0.25, 'thirty frames a second and a hundred and twenty end in the same place');
  // Carried far in one frame, it comes with the hand.
  const n = newNoodle([0, 1, 0], [0, 0, 1]);
  stepNoodle(n, [40, 1, 0], [0, 0, 1], 1 / 60);
  assert.ok(Math.abs(n.p.at(-1)[0] - 40) < 1e-9);
});

test('the skin closes round every knot and a loose one lies its own length', () => {
  let quads = 0, tris = 0;
  const pts = looseNoodle(2, 0.5, 3, 0.7, 4, true);
  assert.ok(Math.abs(lengthOf(pts) - NOODLE.length) < 0.05);
  paintNoodle({ quad: (...a) => { quads++; assert.ok(a.slice(0, 4).flat().every(Number.isFinite)); }, tri: () => tris++ }, pts, NOODLE_COLORS[0]);
  assert.equal(quads, 6 * (NOODLE.knots - 1) + 12);
  assert.equal(tris, 12);
});

test('every wave brings two noodles, a held one stays, and no two are one colour', () => {
  const m = new Match();
  m.onWaveItems = (items) => m.setObjects(items);
  m.washAshore(1, SEA_PERIOD);
  let noodles = [...m.items.values()].filter((it) => it.noodle);
  assert.equal(noodles.length, 2);
  assert.ok(noodles.every((it) => it.kind === 'poke'));
  noodles[0].holder = 0;
  m.washAshore(2, 2 * SEA_PERIOD);
  noodles = [...m.items.values()].filter((it) => it.noodle);
  assert.equal(noodles.length, 3, 'the one in a hand, and two fresh');
  assert.ok(noodles.some((it) => it.holder === 0));
  assert.equal(new Set(m.waveItems.filter((o) => o.noodle).map((o) => o.noodleColor)).size, 3);
  assert.equal(waveNoodles(7, []).length, 2);
});

test('a swing bops whoever is in front, hurts nobody, and the bop is counted and kept', async () => {
  const m = new Match();
  m.onWaveItems = (items) => m.setObjects(items);
  const a = m.join(), b = m.join(), c = m.join();
  m.phase = 'playing';
  m.washAshore(1, SEA_PERIOD);
  const noodle = [...m.items.values()].find((it) => it.noodle);
  noodle.holder = a;
  Object.assign(m.seats[a].player, { x: 0, z: 0, yaw: 0, pitch: 0 });
  Object.assign(m.seats[b].player, { x: 0.2, z: 1.6 }); // in front
  Object.assign(m.seats[c].player, { x: 0, z: -1.6 }); // behind
  const health = m.seats[b].player.health;
  assert.ok(noodleReaches(m.seats[a].player, { x: 0, y: 0, z: 1 }, m.seats[b].player));
  assert.ok(!noodleReaches(m.seats[a].player, { x: 0, y: 0, z: 1 }, m.seats[c].player));
  m.useItem(m.seats[a], { use: true });
  assert.ok(m.events.some((e) => e.type === 'poke' && e.noodle && e.seat === a), 'the arm swings');
  assert.ok(!m.events.some((e) => e.type === 'noodleBop'), 'the foam has not arrived');
  m.tick += Math.round(HZ * NOODLE.contact);
  m.stepNoodles(); m.stepNoodles();
  const bops = m.events.filter((e) => e.type === 'noodleBop');
  assert.equal(bops.length, 1, 'once, on the one in front');
  assert.equal(bops[0].seat, b);
  assert.equal(m.seats[b].player.health, health, 'nobody is hurt');
  assert.ok(m.seats[b].player.vz > 1, 'nudged away');
  assert.equal(m.snapshot().bops[a], 1);
  m.useItem(m.seats[a], { use: true });
  assert.equal(m.events.filter((e) => e.type === 'poke').length, 1, 'not again until the arm is back');

  // The count is the bopper's, with when they were first here (scores.mjs).
  let now = Date.UTC(2026, 11, 19);
  const scores = new ScoreStore(null, { now: () => now });
  const room = { match: m, members: [{ handle: 'ada' }, { name: 'amber-ant' }, null] };
  scores.seen({ handle: 'ada' }, now - 40 * 86400000); // (found in the history: forty days ago)
  scores.tally(room);
  now += 5000;
  scores.tally(room);
  assert.deepEqual(scores.statsOf(room.members[a], a), [a, Date.UTC(2026, 11, 19) - 40 * 86400000, 1, 0, 0]);
  assert.equal(scores.statsOf(room.members[b], b)[2], 0);
});
