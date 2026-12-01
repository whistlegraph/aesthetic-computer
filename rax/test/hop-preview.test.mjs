import assert from 'node:assert/strict';
import test from 'node:test';
import { DT, HZ, move, spawn } from '../world.mjs';
import { gainInk, hopFoot, projectHop } from '../hop-preview.mjs';

test('the in-flight preview ends at the same tick and foot position on a raised platform', () => {
  const platform = { platform: true, xMin: -3, xMax: 3, zMin: -3, zMax: 3, yMax: 1 };
  const player = { ...spawn(0), x: 0, z: 0, y: 4, vy: 1, vz: 2, onGround: false };
  const command = { yaw: 0, fwd: 0, right: 1, buttons: 0 };
  const takeoffSpeed = 2, fixed = [platform];
  const path = projectHop(player, command, takeoffSpeed, 100, [], fixed);
  let actual = player, ticks = 0;
  do {
    ticks++;
    actual = move(actual, command, [], (100 + ticks) * DT, fixed);
  } while (!actual.onGround && ticks < HZ);
  assert.equal(path.points.at(-1).step, ticks);
  assert.deepEqual(path.points.at(-1).foot, hopFoot(actual));
  assert.ok(Math.abs(hopFoot(actual)[1] - 1.035) < 1e-6);
  assert.equal(path.landingGain, Math.hypot(actual.vx, actual.vz) - takeoffSpeed);
  assert.equal(gainInk(path.landingGain), 0x65fa80);
  assert.equal(player.onGround, false);
});

test('the arc ends without a landing marker when a fall outlasts the horizon', () => {
  const player = { ...spawn(0), y: 100, onGround: false };
  const path = projectHop(player, {}, 0, 0, [], []);
  assert.equal(path.landingGain, null);
  assert.equal(path.points.at(-1).step, HZ);
});

test('the hop colors separate a loss, near-level speed and a gain', () => {
  assert.deepEqual([-2, -0.05, 0, 0.05, 2].map(gainInk),
    [0xff5151, 0xffaa42, 0xffaa42, 0xffaa42, 0x65fa80]);
});
