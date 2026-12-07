import assert from 'node:assert/strict';
import test from 'node:test';
import { advancePipe } from '../monowheel.mjs';
import { bowlHeight } from '../skate-bowl.mjs';

import { CFG, move, slabOf, spawn } from '../world.mjs';

const half = 14, lip = half * .965;
const state = (z, speed, lane = 0) => ({
  x: lane, y: 1.7 + bowlHeight(lane, z, half), z, vx: 0, vy: 0, vz: speed, onGround: true,
  yaw: 0, monowheel: { speed, pipe: { yaw: 0, lane } },
});

test('an overshooting stride launches on the coping in either direction', () => {
  for (const sign of [-1, 1]) {
    const before = state(13 * sign, 18 * sign, 2);
    const next = state(15 * sign, 18 * sign, 2);
    advancePipe(before, next, half);
    assert(Math.abs(Math.hypot(next.x, next.z) - lip) < 1e-10);
    assert.equal(next.x, 2);
    assert.equal(next.vy, 18);
    assert.equal(next.vz, 0);
    assert.equal(next.monowheel.pipe.air, 18 * sign);
    const landed = { ...next, vy: 0, onGround: true, monowheel: { ...next.monowheel } };
    advancePipe({ ...next, vy: -5 }, landed, half);
    assert.equal(landed.vz, -5 * sign, 'a shortened air returns only its impact speed');
  }
});

test('a collision outside the lane and a malformed capture release in place', () => {
  for (const patch of [{ x: .121 }, { monowheel: { speed: 8, pipe: { yaw: NaN, lane: 0 } } }]) {
    const before = state(13, 8), next = Object.assign(state(13.6, 8), patch);
    advancePipe(before, next, half);
    assert.equal(next.monowheel.pipe, undefined);
    assert.equal(next.x, patch.x ?? 0);
    assert.equal(next.z, 13.6);
  }
});


const rider = (patch = {}) => ({
  ...spawn(0), x: 0, y: CFG.eyeHeight, z: 0, yaw: 0, bike: true,
  monowheel: { type: 'monowheel', speed: 0 }, ...patch,
});
const coast = (p, fixed = []) => move(p, { yaw: p.yaw, buttons: 0 }, [], 0, fixed);

test('a thin wall takes the normal speed and leaves the wheel rolling along it', () => {
  const wall = { type: 'box', xMin: -8, xMax: 8, zMin: 1, zMax: 1.01, yMin: 0, yMax: 4 };
  const p = rider({ z: .5, yaw: 45, vx: 13, vz: 13, monowheel: { type: 'monowheel', speed: 18.4 } });
  const hit = coast(p, [wall]);
  assert.ok(hit.z < wall.zMin && hit.vx > 12 && Math.abs(hit.vz) < .01);
  assert.ok(hit.monowheel.speed > 12 && hit.monowheel.speed < 14);
  assert.ok(hit.landingHit.mph > 27 && hit.landingHit.mph < 31);
  assert.equal(coast(hit, [wall]).landingHit, undefined);
});

test('touchdown keeps velocity along the tire and reports sideways and vertical impact once', () => {
  const p = rider({ y: CFG.eyeHeight + .02, vx: 12, vy: -16, vz: -4, onGround: false });
  const hit = coast(p);
  assert.ok(hit.onGround && Math.abs(hit.vx) < .01 && hit.vz < -3.9);
  assert.ok(hit.monowheel.speed < 0 && hit.landingHit.mph > 44 && hit.landingHit.mph < 46);
  assert.equal(coast(hit).landingHit, undefined);
});

test('bad capture data is discarded before movement uses its heading', () => {
  const p = rider({ monowheel: { type: 'monowheel', speed: Infinity, roll: Infinity, pipe: { yaw: Infinity, lane: 0 } } });
  const next = coast(p);
  assert.equal(next.monowheel.pipe, undefined);
  assert.ok([next.x, next.yaw, next.vz, next.monowheel.speed, next.monowheel.roll].every(Number.isFinite));
});

test('a fast airborne wheel meets a thin obstacle within the tick', () => {
  const wall = { type: 'box', xMin: -1, xMax: 1, zMin: 1, zMax: 1.01, yMin: 0, yMax: 4 };
  const p = rider({ y: 3, onGround: false, vz: 160, monowheel: { type: 'monowheel', speed: 160 } });
  const hit = coast(p, [wall]);
  assert.ok(hit.z < 1 && hit.vz === 0 && hit.monowheel.speed === 0);
  assert.ok(hit.landingHit.mph > 350);
});

test('surface speed pays for the last rise to the lip', () => {
  const before = state(13, 18), next = state(15, 18);
  next.monowheel.h = bowlHeight(0, 13, half);
  advancePipe(before, next, half, CFG.gravity);
  const energy = p => p.vy ** 2 / 2 + CFG.gravity * p.y;
  assert.ok(Math.abs(energy(next) - energy(before) - 18 ** 2 / 2) < 1e-9);
});

test('a full vertical air returns to its launch height and keeps its speed within one gravity tick', () => {
  const slab = { ...slabOf(half), round: half };
  let p = rider({ ...state(lip, 12), onGround: false, vz: 0, vy: 12 });
  p.y = CFG.eyeHeight + bowlHeight(0, lip, half);
  p.monowheel = { type: 'monowheel', speed: 12, pipe: { yaw: 0, lane: 0, air: 12 } };
  const start = p.y;
  for (let i = 0; i < 90 && !p.onGround; i++) p = coast(p, [slab]);
  assert.ok(p.onGround && Math.abs(p.y - start) < .001);
  assert.equal(p.landingHit, undefined);
  assert.ok(p.vz < 0 && p.monowheel.speed <= 12 && p.monowheel.speed > 12 - CFG.gravity / 60);
});
