import test from 'node:test';
import assert from 'node:assert/strict';
import { dockSwim, arcadeExitKey } from '../dock.mjs';
import { spawn, move } from '../world.mjs';
import { cellarFixtures, POOL, SEA_HALF } from '../basement.mjs';

const dock = { way: 1, bodyAt: { x: -10, z: 3 } };
const swimmer = { ...spawn(0), alive: true, swimming: true, onGround: false,
  x: -10, y: POOL.level + .48, z: 3, vx: 0, vy: 0, vz: 0 };
const idle = { yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0 };

test('focused swimmers correct drift through normal pool movement at different headings', () => {
  for (const yaw of [0, 90, 225]) {
    let p = { ...swimmer, x: -11, z: 3.6 };
    for (let tick = 0; tick < 150; tick++) {
      const cmd = { ...idle, yaw };
      const stroke = dockSwim(dock, p, cmd);
      assert.ok(stroke);
      assert.ok(Math.hypot(stroke.fwd, stroke.right) <= 1.000001);
      p = move(p, { ...cmd, ...stroke }, [], 0, cellarFixtures, false, null, SEA_HALF);
    }
    assert.ok(p.swimming);
    assert.ok(Math.hypot(p.x + 10, p.z - 3) < .15, `heading ${yaw} drifted to ${p.x}, ${p.z}`);
  }
});

test('the stroke damps motion and stops on exit, manual input or loss of normal swimming', () => {
  assert.ok(dockSwim(dock, { ...swimmer, vx: 1 }, idle).right > 0);
  assert.equal(dockSwim(null, swimmer, idle), null);
  assert.equal(dockSwim({ ...dock, way: -1 }, swimmer, idle), null);
  for (const change of [{ swimming: false }, { boat: true }, { alive: false }, { frozen: true },
    { seaTicks: 1 }, { midlife: {} }, { x: 20 }]) {
    assert.equal(dockSwim(dock, { ...swimmer, ...change }, idle), null);
  }
  for (const change of [{ fwd: 1 }, { right: -.5 }, { buttons: 1 }, { bike: true }]) {
    assert.equal(dockSwim(dock, swimmer, { ...idle, ...change }), null);
  }
});

test('F exits an arcade before its cartridge captures the key', () => {
  const arcade = { jukebox: true };
  assert.equal(arcadeExitKey(arcade, { code: 'KeyF' }), true);
  assert.equal(arcadeExitKey(arcade, { code: 'KeyF', repeat: true }), true);
  assert.equal(arcadeExitKey(arcade, { code: 'KeyF', ctrlKey: true }), false);
  assert.equal(arcadeExitKey(arcade, { code: 'KeyW' }), false);
  assert.equal(arcadeExitKey({}, { code: 'KeyF' }), false);
  assert.equal(arcadeExitKey(null, { code: 'KeyF' }), false);
});
