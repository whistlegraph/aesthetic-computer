// 🪢 The maypole's ribbons: ropes that lie on each other and never pass through.
import test from 'node:test';
import assert from 'node:assert/strict';
import { Ribbons, RibbonShape, RIBBONS as R, RIBBON_LINK } from '../ribbons.mjs';
import { createMaypole, holdRibbons, stepRibbon, ribbonNear, MAYPOLE } from '../maypole.mjs';
import { CFG, HZ, spawn } from '../world.mjs';
import { model } from '../paint.mjs';

const TAU = 2 * Math.PI, N = R.links + 1, SEGS = R.count * R.links, NODE = 34;
const cross = (a, b) => [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]], dot = (a, b) => a[0] * b[0] + a[1] * b[1] + a[2] * b[2], less = (a, b) => a.map((v, j) => v - b[j]);

// Every pair of links that went through each other between two shapes: which
// ribbons, and which way. One that is put back at once cancels.
function through(A, B, net) {
  const o = g => (g + (g / R.links | 0)) * 3;
  for (let e = 0; e < SEGS; e++) for (let g = e + 3; g < SEGS; g++) {
    const a = o(e), b = o(g);
    if (Math.abs(A[a] - A[b]) > 1 || Math.abs(A[a + 1] - A[b + 1]) > 1 || Math.abs(A[a + 2] - A[b + 2]) > 1) continue;
    const at = (o, t) => [0, 1, 2].map(j => A[o + j] + (B[o + j] - A[o + j]) * t);
    const side = t => { const p = at(a, t), q = at(b, t); return dot(less(q, p), cross(less(at(a + 3, t), p), less(at(b + 3, t), q))); };
    const from = side(0);
    if (from * side(1) >= 0) continue;
    let lo = 0, hi = 1;
    for (let n = 0; n < 40; n++) { const t = (lo + hi) / 2; if (side(t) * from > 0) lo = t; else hi = t; }
    const p = at(a, lo), q = at(b, lo), u = less(at(a + 3, lo), p), v = less(at(b + 3, lo), q), w = less(p, q);
    const uu = dot(u, u), uv = dot(u, v), vv = dot(v, v), uw = dot(u, w), vw = dot(v, w), det = uu * vv - uv * uv;
    if (det < 1e-9) continue;
    const s = (uv * vw - vv * uw) / det, t = (uu * vw - uv * uw) / det;
    if (s < 0 || s > 1 || t < 0 || t > 1) continue;
    const key = (e / R.links | 0) + '-' + (g / R.links | 0);
    net[key] = (net[key] || 0) - Math.sign(from);
  }
}
// A hand at `node` of ribbon `i` going round at `way` rad/s, no further out than it gives.
const round = (r, i, way, t, out = 8, y = 6) => {
  const u = Math.min(1, t / 1.5), a = i * TAU / R.count + way * t, far = 2 + (out - 2) * u, h = [Math.sin(a) * far, 2 + (y - 2) * u, Math.cos(a) * far];
  const b = r.bears(i, NODE), d = less(h, [b.x, b.y, b.z]), m = Math.min(1, b.free / Math.hypot(...d));
  return { i, node: NODE, x: b.x + d[0] * m, y: Math.max(1, b.y + d[1] * m), z: b.z + d[2] * m };
};
const stretch = r => { let most = 0; for (let i = 0; i < R.count; i++) for (let o = i * N * 3, end = o + R.links * 3; o < end; o += 3) most = Math.max(most, Math.hypot(r.at[o + 3] - r.at[o], r.at[o + 4] - r.at[o + 1], r.at[o + 5] - r.at[o + 2]) / RIBBON_LINK); return most; };
const wound = (r, i) => { const n = r.bears(i, NODE); return n.wound; };

test('ribbons swung across each other lie across each other and never go through', () => {
  const r = new Ribbons(), net = {}, was = r.at.slice(), watch = X => { through(was, X, net); was.set(X); };
  let fast = 0, last = null;
  for (let n = 0; n < 6 * HZ; n++) {
    const t = n / HZ, hands = [round(r, 0, 1.5, t), round(r, 4, -1.4, t, 7, 5)], now = hands[0];
    if (last) fast = Math.max(fast, Math.hypot(now.x - last.x, now.y - last.y, now.z - last.z) * HZ);
    last = now;
    r.step(hands, 1 / HZ, watch);
  }
  assert.ok(fast > 10, `as fast as a swing: ${fast}`);
  assert.deepEqual(Object.entries(net).filter(([, k]) => k), []);
  assert.ok(stretch(r) < 1.15, `stretched ${stretch(r)}`);
  assert.ok(wound(r, 0) > 5 && wound(r, 4) < -5);
  for (let o = 0; o < r.at.length; o += 3) assert.ok(r.at[o + 1] > 0 && Math.hypot(r.at[o], r.at[o + 2]) > R.pole, 'out of the pole and the ground');
});

test('what two plait stays when they let go, and sleeps', () => {
  const r = new Ribbons();
  assert.ok(r.asleep);
  for (let n = 0; n < 6 * HZ; n++) r.step([round(r, 0, 1.3, n / HZ), round(r, 4, -1.3, n / HZ, 7, 5)], 1 / HZ);
  const a = wound(r, 0), b = wound(r, 4);
  let n = 0;
  while (!r.asleep) { r.step([], 1 / HZ); assert.ok(++n <= (R.tired + 1) * HZ, 'it goes to sleep'); }
  assert.ok(wound(r, 0) > a * .75 && wound(r, 4) < b * .75, `${a} ${b} then ${wound(r, 0)} ${wound(r, 4)}`);
  for (let i = 0; i < R.count; i++) { const o = (i * N + R.links) * 3; assert.ok(Math.hypot(r.at[o], r.at[o + 2]) < 4 && r.at[o + 1] < 4.2, `they hang, not stand in the air: ${r.at.subarray(o, o + 3)}`); }
  assert.ok(r.pack());
  const lies = r.at.slice();
  r.step([], 1 / HZ);
  assert.deepEqual(r.at, lies);
  assert.equal(r.pack(), null, 'nothing is told of ribbons that lie still');
});

test('going back the other way undoes it', () => {
  const r = new Ribbons();
  const go = t => { const u = Math.min(t, 6) - Math.max(0, t - 6); return round(r, 0, u ? 1.2 * u / t : 0, t); };
  for (let n = 1; n <= 6 * HZ; n++) r.step([go(n / HZ)], 1 / HZ);
  const far = wound(r, 0);
  for (let n = 6 * HZ + 1; n <= 12 * HZ; n++) r.step([go(n / HZ)], 1 / HZ);
  assert.ok(far > 5 && Math.abs(wound(r, 0)) < 1.6, `${far} then ${wound(r, 0)}`);
});

test('the same hands make the same ribbons, and the page reads what the room told', () => {
  const a = new Ribbons(), b = new Ribbons(), page = new RibbonShape();
  for (let n = 0; n < 4 * HZ; n++) {
    for (const r of [a, b]) r.step([round(r, 1, 1.4, n / HZ), round(r, 2, -1, n / HZ)], 1 / HZ);
    if (n % R.every === 0) { const word = a.pack(); if (word) assert.ok(page.take(word, n * 1000 / HZ)); }
  }
  assert.deepEqual(a.at, b.at);
  const word = a.pack(true);
  assert.ok(JSON.stringify(word).length < 1400);
  page.take(word, 5000);
  const seen = page.read(6000);
  for (let o = 0; o < seen.length; o++) assert.ok(Math.abs(seen[o] - a.at[o]) < .01);
  assert.equal(page.take({ which: 3, at: btoa('short') }, 1), false);
});

test('a swing is predicted from the player alone, over the wire and back', () => {
  const r = new Ribbons(), s = { player: { ...spawn(0), alive: true, x: 0, y: CFG.eyeHeight, z: 2.1, yaw: 90, onGround: true } }, cmd = { fwd: 1, yaw: 90, pitch: 0, buttons: 0 };
  holdRibbons([s], r, 1 / HZ);
  assert.equal(ribbonNear(s.player).i, 0);
  const page = JSON.parse(JSON.stringify(s.player));
  s.player = stepRibbon(s.player, { ...cmd, buttons: 1, jumpPressed: true }, CFG);
  assert.deepEqual(stepRibbon(page, { ...cmd, buttons: 1, jumpPressed: true }, CFG), s.player);
  for (let n = 0; n < 5 * HZ; n++) {
    holdRibbons([s], r, 1 / HZ);
    const page = JSON.parse(JSON.stringify(s.player)), was = JSON.stringify(s.player);
    const next = stepRibbon(s.player, cmd, CFG);
    assert.equal(JSON.stringify(s.player), was);
    assert.deepEqual(stepRibbon(page, cmd, CFG), next);
    s.player = next;
    const b = next.ribbon;
    assert.ok(b && Math.hypot(next.x - b.x, next.y + MAYPOLE.hand - b.y, next.z - b.z) < b.free + .35);
  }
  assert.ok(Math.abs(s.player.ribbon.wound) > 2);
});

test('the ribbons are drawn finite, to the hands that hold them, with no shape told and with one', () => {
  const draw = createMaypole(model, ink => ink), r = new Ribbons(), shape = new RibbonShape();
  for (let n = 0; n < 3 * HZ; n++) r.step([round(r, 0, 1.4, n / HZ)], 1 / HZ);
  shape.take(r.pack(true), 0);
  const p = { ...spawn(0), alive: true, x: 4, y: 5, z: 3, ribbon: { i: 0, node: NODE, ...r.bears(0, NODE) } };
  for (const still of [false, true]) for (const told of [shape, null]) for (const players of [[], [p]]) {
    const seen = [];
    draw(mesh => seen.push(mesh), { now: 3000, weather: { wind: 6, gust: 9, from: 200 }, players, me: null, seat: -1, still, shape: told });
    assert.equal(seen.length, 2);
    for (const mesh of seen) assert.ok(mesh.every(Number.isFinite));
    if (!players.length) continue;
    let near = Infinity;
    for (let o = 0; o < seen[1].length; o += 6) near = Math.min(near, Math.hypot(seen[1][o] - p.x, seen[1][o + 1] - p.y - MAYPOLE.hand, seen[1][o + 2] - p.z));
    assert.ok(near < .1, `at the hand: ${near}`);
  }
});

test('eight held at once keep a tick cheap', () => {
  const r = new Ribbons(), ms = [];
  for (let n = 0; n < 8 * HZ; n++) {
    const hands = Array.from({ length: 8 }, (_, i) => round(r, i, i % 2 ? 1.2 : -1.3, n / HZ, 6 + i % 3, 4 + i % 4)), at = performance.now();
    r.step(hands, 1 / HZ);
    ms.push(performance.now() - at);
  }
  ms.sort((a, b) => a - b);
  const mean = ms.reduce((a, b) => a + b) / ms.length;
  console.log(`eight held: mean ${mean.toFixed(2)} ms, middle ${ms[ms.length >> 1].toFixed(2)}, 99th ${ms[ms.length * .99 | 0].toFixed(2)}`);
  assert.ok(ms[ms.length >> 1] < 4);
});
