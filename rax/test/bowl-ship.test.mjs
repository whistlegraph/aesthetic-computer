import test from 'node:test';
import assert from 'node:assert/strict';
import { CFG, HZ, move, slabOf, spawn, STAGE_HALF } from '../world.mjs';
import { SHIP_SEA, shipBoxes, voyage, bowBearing, fromDeck, seaFrame } from '../bowl-ship.mjs';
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

test('the bowl is its own raft: it turns, drifts and heaves by the clock alone, and the sea and sky turn the other way', () => {
  const t = Date.UTC(2026, 11, 14) / 1000, a = voyage(t), b = voyage(t + 60);
  assert.deepEqual(voyage(t), a, 'two eyes at one moment see one raft');
  assert.notEqual(a.spin, b.spin); assert.notDeepEqual(a.drift, b.drift);
  assert.ok(Math.abs(a.heave) < .3 && bowBearing(a) >= 0 && bowBearing(a) < 360);
  // A star due north stands at minus the bow's bearing from the deck's +z.
  const north = fromDeck(a, { x: 0, y: 0, z: 1 }), bow = bowBearing(a) * Math.PI / 180;
  assert.ok(Math.abs(north.x + Math.sin(bow)) < 1e-9 && Math.abs(north.z - Math.cos(bow)) < 1e-9);
  // The sea's squares stay within reach of the eye, and no hull is left: only the tub's posts and the stair.
  const sea = seaFrame(a, { x: 3, z: -4 });
  assert.equal(sea.tiles.length, 3);
  assert.ok(sea.tiles.some(([x, z]) => Math.hypot(x - 3, z + 4) < 180));
  assert.ok(shipBoxes.every(box => box.yMax <= 3.9), 'nothing stands above the walkway');
});

test('the cliffs are opt-in and retired room names lead home', () => {
  assert.equal(PARTITIONS.length, 0);
  for (const room of ['cliffs', '-4,0,0', 'laklok', '4,0,0']) assert.ok(inactiveRegion(room));
});
