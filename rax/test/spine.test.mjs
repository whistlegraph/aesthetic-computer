import test from 'node:test';
import assert from 'node:assert/strict';
import { SPINE, BREATH_IN, breathVolume, tidalAt, spring2, newSpine, breathe, bend } from '../spine.mjs';

const at = (s, x, y, z, nx = 0, ny = 0, nz = 1) => { const out = new Float64Array(6); bend(s, x, y, z, nx, ny, nz, out, 0, out, 3); return [...out]; };
const near = (a, b, e = 1e-9) => Math.abs(a - b) <= e;

test('a body that has not breathed yet rests exactly as it was made', () => {
  const s = newSpine();
  assert.deepEqual(at(s, 0.1, 1.0, 0.12, 0, 0, 1), [0.1, 1.0, 0.12, 0, 0, 1]);
});

test('a breath goes in over 1/2.2 of it and out over the rest, smoothly', () => {
  assert.equal(breathVolume(0), 0);
  assert.ok(near(breathVolume(BREATH_IN), 1));
  assert.ok(breathVolume(BREATH_IN / 2) > 0.49 && breathVolume(BREATH_IN / 2) < 0.51);
  assert.ok(near(breathVolume(1), 0));
  for (let f = 0; f < 1; f += 0.01) assert.ok(Math.abs(breathVolume(f + 0.001) - breathVolume(f)) < 0.01); // (no jumps, even across the turn)
});

test('faster breathing is deeper, as the table has it', () => {
  assert.equal(tidalAt(12), 0.5);
  assert.equal(tidalAt(20), 2);
  assert.equal(tidalAt(60), 3);
  for (let r = 12; r < 35; r++) assert.ok(tidalAt(r + 1) >= tidalAt(r));
});

test('the spring settles on its target, overshooting a little first', () => {
  let x = 0, v = 0, most = 0;
  for (let i = 0; i < 240; i++) { [x, v] = spring2(x, v, 1, 2.2, 0.38, 0, 1 / 60); most = Math.max(most, x); }
  assert.ok(near(x, 1, 1e-3));
  assert.ok(most > 1.05 && most < 1.4, `overshoot ${most}`);
});

test('the spine bends between pinned ends: the pelvis and the neck stay where the stiff trunk had them', () => {
  const s = { ...newSpine(), breathing: true, flex: 0.2, side: -0.15, twist: 0 };
  for (const y of [SPINE.foot, SPINE.top]) {
    const [x, y2, z] = at(s, 0, y, 0);
    assert.ok(near(x, 0) && near(y2, y) && near(z, 0), `the spine's end at ${y} moved to ${x}, ${y2}, ${z}`);
  }
  // Leaning in rounds the back: the middle of the spine bows back by L·δ/4, the most a cubic with those end angles can.
  const L = SPINE.top - SPINE.foot, [, , zMid] = at(s, 0, (SPINE.foot + SPINE.top) / 2, 0);
  assert.ok(near(zMid, -L * 0.2 / 4), `bow ${zMid}`);
});

test('the skin is turned, never stretched, by the bend: a row keeps its shape, and the ways it faces stay unit', () => {
  const s = { ...newSpine(), breathing: true, flex: 0.25, side: 0.2, twist: 0.12 };
  const y = 1.0, row = [[0.18, 0], [0, 0.12], [-0.18, 0], [0, -0.12]].map(([x, z]) => at(s, x, y, z, x / 0.18, 0, z / 0.12));
  const d = (a, b) => Math.hypot(a[0] - b[0], a[1] - b[1], a[2] - b[2]);
  assert.ok(near(d(row[0], row[2]), 0.36, 1e-9));
  assert.ok(near(d(row[1], row[3]), 0.24, 1e-9));
  for (const p of row) assert.ok(near(Math.hypot(p[3], p[4], p[5]), 1, 1e-9));
});

test('a breath in moves the belly and chest out at the front and the shoulders up, and leaves the back of the spine', () => {
  const s = { ...newSpine(), breathing: true, ab: 1, rc: 1 };
  const belly = at(s, 0, 0.9, 0.12, 0, 0, 1), chest = at(s, 0, 1.1, 0.13, 0, 0, 1), side = at(s, 0.2, 1.1, 0, 1, 0, 0);
  const back = at(s, 0, 1.0, -0.12, 0, 0, -1), shoulder = at(s, 0.17, 1.25, 0, 0, 1, 0);
  assert.ok(belly[2] > 0.12 + 0.005, `belly ${belly[2]}`);
  assert.ok(chest[2] > 0.13 + 0.005 && chest[1] > 1.1, `chest ${chest[2]} ${chest[1]}`); // (pump handle: out and up)
  assert.ok(side[0] > 0.2 + 0.003, `ribs ${side[0]}`); // (bucket handle: out at the sides)
  assert.ok(near(back[2], -0.12, 1e-6), `back ${back[2]}`);
  assert.ok(shoulder[1] > 1.25 + 0.004, `shoulder ${shoulder[1]}`);
});

test('breathe follows the rig: lean rounds the spine, a run deepens the breath, a landing throws the belly', () => {
  const s = newSpine(), rig = { lean: 0.4, tilt: 0, phase: 0, amp: 0, bpm: 66, breathPhase: BREATH_IN };
  for (let i = 0; i <= 180; i++) breathe(s, rig, 0, i * 1000 / 60);
  assert.ok(near(s.flex, 0.45 * 0.4 - 0.03 * s.rc, 1e-3), `flex ${s.flex}`);
  const calm = s.rc;
  breathe(s, { ...rig, bpm: 160 }, 0, 181 * 1000 / 60);
  assert.ok(s.rc > calm * 2, `deep ${s.rc} vs ${calm}`);
  const t = newSpine();
  let thrown = 0;
  for (let i = 0; i < 40; i++) { breathe(t, rig, i < 10 ? -i * 0.15 : -1.35, i * 1000 / 60); if (i >= 10) thrown = Math.max(thrown, Math.abs(t.gut)); } // (falling, then stopped dead)
  assert.ok(thrown > 0.006 && thrown <= 0.02, `gut ${thrown}`);
  for (let i = 40; i < 160; i++) breathe(t, rig, -1.35, i * 1000 / 60);
  assert.ok(Math.abs(t.gut) < 0.0005, `still ${t.gut}`); // (and it settles)
});

test('a shoulder rides its collarbone: still with the arm down, up with it overhead, forward with a reach, and the trunk over it follows', async () => {
  const { girdle, CLAVICLE } = await import('../spine.mjs');
  const [hangUp, hangOn] = girdle(0, -1, 0, 1, 0);
  assert.ok(near(hangUp, 0) && near(hangOn, 0));
  const [overUp] = girdle(0, 1, 0, 1, 0);
  assert.ok(overUp > 0.04 && overUp < CLAVICLE * Math.sin(0.5), `overhead ${overUp}`); // (about 20° of collarbone, never more than ~29°)
  const [, reachOn] = girdle(1, 0, 0, 1, 0);
  assert.ok(reachOn > 0.03 && reachOn < 0.06, `reach ${reachOn}`);
  const [, backOn] = girdle(-0.3, -0.95, 0, 1, 0);
  assert.ok(backOn < 0, 'a hand swung back takes the shoulder back');
  const s = { ...newSpine(), breathing: true };
  s.girdleR[0] = 0.05; s.girdleR[1] = 0.02;
  const right = at(s, 0.17, 1.22, 0, 1, 0, 0), left = at(s, -0.17, 1.22, 0, -1, 0, 0), belly = at(s, 0.17, 0.9, 0.1);
  assert.ok(right[1] > 1.22 + 0.03 && right[2] > 0.01, `right shoulder ${right}`);
  assert.ok(near(left[1], 1.22) && near(left[2], 0), 'the other shoulder stays');
  assert.ok(near(belly[1], 0.9) && near(belly[2], 0.1), 'and the belly');
});
