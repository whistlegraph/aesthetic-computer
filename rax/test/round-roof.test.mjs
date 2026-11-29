import test from 'node:test';
import assert from 'node:assert/strict';
import { move, spawn, slabOf, onSlab, slabOut, slabEdge, slabNearest, surfaceHit, STAGE_HALF, DT, CFG } from '../world.mjs';
import { interpolate } from '../net.mjs';

// ⭕ The plain roof is a disc (world.mjs slabOf `round`). Under node's tests the roof is the full one, so the disc is made here by hand, as slabOf makes it on a plain roof.
const R = STAGE_HALF, disc = { ...slabOf(R), round: R };

test('a round roof is its disc: the corners of its square are air', () => {
  assert.ok(onSlab(disc, 0, 0) && onSlab(disc, R - 0.01, 0) && onSlab(disc, 0, -R + 0.01));
  assert.ok(!onSlab(disc, R * 0.8, R * 0.8), 'a corner of the square is off it');
  assert.ok(onSlab(slabOf(8), 7.9, 7.9), 'a square roof keeps its corners');
  assert.equal(slabOut(disc, 0, 0), 0);
  assert.ok(Math.abs(slabOut(disc, R, 0) - 1) < 1e-9 && Math.abs(slabEdge(disc, R - 2, 0) - 2) < 1e-9);
  const [x, z] = slabNearest(disc, 30, 40);
  assert.ok(Math.abs(Math.hypot(x, z) - R) < 1e-9);
});

test('a body stands anywhere on the disc and falls from a corner of its square', () => {
  const stand = (x, z) => {
    let p = { ...spawn(0, 1, R), x, z, vx: 0, vz: 0, vy: 0 };
    for (let k = 0; k < 90; k++) p = move(p, { fwd: 0, right: 0, yaw: 0, pitch: 0, buttons: 0 }, [], k * DT, [disc], false, null, R);
    return p.y - CFG.eyeHeight;
  };
  assert.ok(Math.abs(stand(0, 0)) < 0.05, 'the middle holds');
  assert.ok(Math.abs(stand(R - 0.5, 0)) < 0.05, 'just inside the edge holds');
  assert.ok(stand(R * 0.8, R * 0.8) < -3, 'a corner of the square does not');
});

test('a round goes through the air at a corner and meets the disc', () => {
  const down = { x: 0, y: -1, z: 0 };
  assert.ok(surfaceHit({ x: 1, y: 2, z: 1 }, down, 10, [], 0, R, null, disc), 'the disc is met');
  assert.equal(surfaceHit({ x: R * 0.8, y: 2, z: R * 0.8 }, down, 10, [], 0, R, null, disc), null, 'the corner is not');
});

// 🎞️ In a replay a body is carried through its last living step (net.mjs interpolate `carry`): at the end of a fall it was held still for that step and then set down.
test('a replay carries a falling body through the step it dies on', () => {
  const body = (y, alive = true) => ({ x: 0, y, z: 0, yaw: 0, pitch: 0, life: 1, alive });
  const log = [{ tick: 10, players: [body(-100)] }, { tick: 11, players: [body(-101)] }, { tick: 12, players: [body(-102)] }, { tick: 13, players: [body(-102.4, false)] }];
  assert.equal(interpolate(log, 12.5, 0).y, -102, 'live: held');
  const carried = interpolate(log, 12.25, 0, 0, false, true).y;
  assert.ok(carried < -102 && carried >= -102.4, `carried on down (${carried})`);
  assert.equal(interpolate(log, 12.9, 0, 0, false, true).y, -102.4, 'and no further than where it died');
  assert.equal(interpolate(log, 13, 0, 0, false, true).alive, false);
});
