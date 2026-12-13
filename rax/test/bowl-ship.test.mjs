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
  // The sea's squares stay within reach of the eye, and no hull is left: only the tub's posts.
  const sea = seaFrame(a, { x: 3, z: -4 });
  assert.equal(sea.tiles.length, 3);
  assert.ok(sea.tiles.some(([x, z]) => Math.hypot(x - 3, z + 4) < 180));
  assert.ok(shipBoxes.every(box => box.yMax <= 3.9), 'nothing stands above the walkway');
});

test('the cliffs are opt-in and retired room names lead home', () => {
  assert.equal(PARTITIONS.length, 0);
  for (const room of ['cliffs', '-4,0,0', 'laklok', '4,0,0']) assert.ok(inactiveRegion(room));
});

test('a swimmer leaps out of the sea on jump, and with wings on flaps up past the walkway', () => {
  const walls = [{ ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true }, ...shipBoxes];
  assert.ok(!shipBoxes.some(box => box.drawn), 'no stair is left');
  const swim = (p, cmd, tick) => move(p, {seq:tick, yaw:0,pitch:0,fwd:0,right:0,buttons:0, ...cmd}, [], tick/HZ, walls, false, null, STAGE_HALF);
  for (const wings of [undefined, 3]) {
    let p = { ...spawn(0), x: 24, z: 0, y: 0, onGround: false, ...(wings ? { wings } : {}) }, tick = 0, top = -Infinity;
    for (; tick < HZ * 3; tick++) p = swim(p, {}, tick);
    assert.ok(p.swimming);
    for (let n = 0; n < HZ * 6; n++, tick++) {
      const press = n % 20 === 0; // (a press every third of a second: the leap, then the flaps)
      p = swim(p, { buttons: press && (wings || n === 0) ? 1 : 0, jumpPressed: press && (wings || n === 0) }, tick);
      top = Math.max(top, p.y);
    }
    if (wings) assert.ok(top - CFG.eyeHeight > 3.88, `feet above the walkway: ${top}`);
    else { assert.ok(top > SHIP_SEA.level + 2.5, `a leap: ${top}`); assert.ok(p.swimming, 'and back in the sea'); }
  }
});
