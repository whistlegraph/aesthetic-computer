import assert from 'node:assert/strict';
import test from 'node:test';
import { StageFlag } from '../stage-flag.mjs';
import {
  CFG,
  MAX_PLAYERS,
  STAGE,
  STAGE_FLAG,
  STAGE_RACK,
  halfOf,
  move,
  roofBoxes,
  spawn,
} from '../world.mjs';
import { BALLOON_NOZZLE } from '../balloons.mjs';

const START = 1730000000;
const wind = (x, z) => () => ({ x, y: 0, z });
function run(flag, seconds, fps, air, start = START) {
  for (let frame = 0; frame <= Math.round(seconds * fps); frame++) flag.update(start + frame / fps, air);
  return flag;
}
const fly = (flag) => Array.from(flag.points.subarray(30, 33));

test('hoist stays pinned while the fly droops, opens downwind, and reverses with the wind', () => {
  const flag = run(new StageFlag(), 3, 60, wind(0, 0));
  const hoist = flag.points.filter((_, i) => Math.floor(i / 3) % 11 === 0);
  const [x, y, z] = fly(flag);
  assert(Math.hypot(x, z) < 0.65 && y < STAGE_FLAG.height - 1.5);
  run(flag, 3, 60, wind(9, 0), START + 3);
  const east = fly(flag);
  assert(east[0] > 1.7 && east[1] > y + 1);
  run(flag, 3, 60, wind(-9, 0), START + 6);
  const west = fly(flag);
  assert(west[0] < -1.7 && Math.abs(west[2]) < 0.6);
  assert.deepEqual(
    flag.points.filter((_, i) => Math.floor(i / 3) % 11 === 0),
    hoist,
  );
});
test('wind speed changes flutter, and fixed steps give the same mesh at 24 and 144 fps', () => {
  const flaps = (speed) => {
    const flag = run(new StageFlag(), 6, 60, wind(speed, 0));
    const offsets = [];
    for (let i = 0; i < 90; i++) {
      flag.update(START + 6 + i / 60, wind(speed, 0));
      offsets.push(fly(flag)[2]);
    }
    return Math.max(...offsets) - Math.min(...offsets);
  };
  assert(flaps(12) > flaps(2) + 0.14);
  const air = (t) => ({ x: 5 + 2 * Math.sin(t), y: 0.1, z: -2 });
  const slow = run(new StageFlag(), 2, 24, air),
    fast = run(new StageFlag(), 2, 144, air);
  assert.deepEqual(slow.vertices, fast.vertices);
  const reused = slow.vertices;
  assert.equal(slow.update(START + 300, wind(0, 0)), reused);
  assert(reused.every(Number.isFinite));
  assert(Math.max(...slow.points) <= STAGE_FLAG.height);
});
test('stage collision stops a walking body at the mast and clears the range and every spawn', () => {
  const half = halfOf(STAGE),
    fixtures = roofBoxes(half, STAGE),
    pole = fixtures.filter((b) => b.fixture === 'flagpole');
  assert(pole.length && !roofBoxes(half, 'elsewhere').some((b) => b.fixture === 'flagpole'));
  assert(Math.abs(STAGE_FLAG.x) > STAGE_FLAG.radius + CFG.playerRadius);
  assert(Math.abs(STAGE_FLAG.z - STAGE_RACK.z) > 6 && Math.abs(STAGE_FLAG.z - BALLOON_NOZZLE.z) > 6);
  for (let seat = 0; seat < MAX_PLAYERS; seat++) {
    const p = spawn(seat, 1, half);
    assert(Math.hypot(STAGE_FLAG.x - p.x, STAGE_FLAG.z - p.z) > 1);
  }
  let body = { ...spawn(0, 1, half), x: STAGE_FLAG.x, z: STAGE_FLAG.z - 2, yaw: 0 };
  for (let i = 0; i < 60; i++) body = move(body, { fwd: 1, yaw: 0 }, [], i / 60, fixtures, false, null, half);
  assert(Math.abs(body.z - (Math.min(...pole.filter((b) => b.yMin === 0).map((b) => b.zMin)) - CFG.playerRadius)) < 0.03);
});
