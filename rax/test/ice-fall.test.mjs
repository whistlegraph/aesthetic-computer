import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { CFG, HZ, ICE, ICE_BOWL, STAGE, STAGE_HALF, move, roofBoxes, spawn } from '../world.mjs';
import { RAXBOWLPOLE } from '../raxbowlpole.mjs';
import { voyage } from '../bowl-ship.mjs';
import { ICE_FALL, landingDamage } from '../landing.mjs';

const ground = { ice: roofBoxes(STAGE_HALF, STAGE, ICE_BOWL), bowl: roofBoxes(STAGE_HALF, STAGE, true) };
const inverted = { footTrick: 'sideflip', flipTicks: 30, footFrames: 14, flipSide: 1 };

// Fall `height` metres at `x`, from a stop or with `vy`, and say what the body met.
function drop(x, height, { vy = 0, mode = ICE_BOWL, posture, sky } = {}) {
  const course = voyage(1.8e9, mode);
  let p = { ...spawn(0, 1, STAGE_HALF), x, z: 0, y: CFG.eyeHeight + height, vx: 0, vy, vz: 0, onGround: false };
  if (sky) p.skyEntry = true; else delete p.skyEntry;
  for (let seq = 1; seq < 1200; seq++) {
    if (posture && p.y < CFG.eyeHeight + 4) Object.assign(p, posture);
    p = move(p, { seq, yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0 }, [], 0, mode === ICE_BOWL ? ground.ice : ground.bowl, false, null, STAGE_HALF, null, null, course);
    if (p.landingHit) return landingDamage(p.landingHit);
    if (p.onGround) return 0;
  }
  assert.fail('never came down');
}

for (const [where, x] of [['on the block', 30], ['past its edge', ICE.half + 20]]) test('a fall on the feet ' + where, () => {
  for (const height of [1, 5, 10]) assert.equal(drop(x, height), 0, String(height));
  assert.equal(drop(x, RAXBOWLPOLE.plate, { vy: CFG.jumpVelocity + 1.5 }), 0, 'a flip off the top of the maypole');
  const some = drop(x, 24), more = drop(x, 27);
  assert.ok(some > 0 && more > some && more < 100, some + ' ' + more);
  for (const height of [31, 100, 300]) assert.equal(drop(x, height), 100, String(height));
  assert.ok(drop(x, 5, { posture: inverted }) > 60, 'on the head it is sooner');
  if (x < ICE.half) assert.equal(drop(x, 80, { sky: true }), 0, 'an arrival from the sky is no fall');
});

test('off the ice the feet still take any fall', () => {
  assert.equal(landingDamage({ mph: 300, up: 1 }), 0);
  assert.equal(drop(6, 100, { mode: true }), 0);
});

function room() {
  const m = new Match(), seat = m.join(), p = m.seats[seat].player;
  return { m, seat, land(contact) { m.seats[seat].player.landingHit = contact; m.landBody(m.seats[seat], m.seats[seat].player, { ...p }); return m.seats[seat].player; } };
}

test('from far up the body bursts, counts once and stands again', () => {
  const { m, seat, land } = room(), p = land({ mph: 150, up: 1, ice: true });
  assert.ok(!p.alive && p.gibbed && !p.landingDeath);
  const gibs = m.snapshot().events.filter(e => e.type === 'gib');
  assert.equal(gibs.length, 1);
  assert.ok(gibs[0].fell && gibs[0].ice && gibs[0].kind === 'blast' && gibs[0].impactSpeed > 60);
  assert.deepEqual(m.deaths, [{ seat, attacker: -1, fell: true }]);
  for (let i = 0; i < 5 * HZ; i++) m.step();
  assert.ok(m.seats[seat].player.alive);
  assert.equal(m.snapshot().players[seat].deaths, 1);
});

test('a slower end leaves the body whole, and a middling fall only hurts', () => {
  const slow = room().land({ mph: ICE_FALL.gib - 10, up: -1, ice: true });
  assert.ok(!slow.alive && !slow.gibbed && slow.landingDeath);
  const hurt = room().land({ mph: (ICE_FALL.free + ICE_FALL.gib) / 2, up: 1, ice: true });
  assert.ok(hurt.alive && hurt.health === 50);
});
