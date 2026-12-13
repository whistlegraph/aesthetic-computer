import test from 'node:test';
import assert from 'node:assert/strict';
import { CFG, HZ, move, slabOf, spawn, STAGE_HALF } from '../world.mjs';
import { SHIP_SEA, shipBoxes, voyage } from '../bowl-ship.mjs';
import { inactiveRegion, PARTITIONS } from '../partitions.mjs';

test('the ship sails on a shared great circle and floats a swimmer alongside', () => {
  const start = Date.UTC(2026, 11, 13) / 1000;
  const a = voyage(start), b = voyage(start + 1);
  assert.ok(b.longitude > a.longitude && b.latitude > a.latitude);
  assert.equal(b.crestOffset - a.crestOffset, b.speed);
  const walls = [{ ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true }, ...shipBoxes];
  for (const [x,y] of [[24,0], [0,-9]]) {
    let p = { ...spawn(0), x, z: 0, y, onGround: false };
    for (let tick = 0; tick < HZ * 3; tick++) {
      p = move(p, {seq:tick, yaw:0,pitch:0,fwd:0,right:0,buttons:0}, [], tick/HZ, walls, false, null, STAGE_HALF);
      if (x === 0) assert.ok(p.y < 0, 'a swimmer under the keel stays below deck');
    }
    if (x === 24) {
      assert.ok(p.swimming);
      assert.ok(Math.abs(p.y - SHIP_SEA.level) < CFG.eyeHeight);
    }
  }
});

test('the cliffs are opt-in and retired room names lead home', () => {
  assert.equal(PARTITIONS.length, 0);
  for (const room of ['cliffs', '-4,0,0', 'laklok', '4,0,0']) assert.ok(inactiveRegion(room));
});
