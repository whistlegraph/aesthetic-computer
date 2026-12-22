import test from 'node:test';
import assert from 'node:assert/strict';
import { command, reconcile } from '../net.mjs';
import { move, spawn } from '../world.mjs';

test('replaying a retired cabin mid-spin clears the trick and cannot restart flight', () => {
  const rider = { ...spawn(0), x: 0, y: 6, z: 0, bike: true, onGround: false,
    bikeGesture: { tap: 8 }, bikeSpinLeft: 171, bikeSpinSide: 1, bikeTurn: 9,
    bikeAward: { name: 'Side Dash', seq: 1 } };
  for (const axes of [[1, 0, 0, 0, 1], [1, 0, -1, 0, 1]]) {
    const cmds = axes.map((right, i) => command({ seq: i + 2, right, yaw: 0, pitch: 0, fwd: 0, buttons: 0 }));
    const next = cmds.reduce((p, cmd) => move(p, cmd), rider);
    assert.deepEqual(reconcile(rider, cmds, 1).player, next);
    assert.ok(!next.bike && !next.monowheel && next.y < rider.y);
    for (const key of ['bikeGesture', 'bikeSpinLeft', 'bikeSpinSide', 'bikeTurn', 'bikeAward'])
      assert.equal(next[key], undefined, key);
  }
});
