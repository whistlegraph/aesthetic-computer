import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { HZ } from '../world.mjs';

function rocketDeath(rox = true) {
  const match = new Match();
  const seat = match.join(), owner = match.join();
  match.step();
  const s = match.seats[seat], p = s.player;
  const life = p.life;
  match.explode({ x:p.x, y:p.y-.7, z:p.z, owner, rox,
    dir:{ x:0, y:0, z:1 }, born:match.tick, id:1 }, seat);
  assert.equal(s.player.alive, false);
  assert.equal(s.player.midlife.phase, 'fall');
  let seq = 0;
  function step(fwd = 0) {
    match.input(seat, [{ seq:++seq, fwd, right:0, yaw:0, pitch:0, buttons:0 }]);
    match.step();
  }
  return { match, s, life, step };
}

test('a launcher victim can wait two seconds before moving into the gib shop', () => {
  const { s, life, step } = rocketDeath();
  for (let i = 0; i < 2 * HZ; i++) step();
  assert.equal(s.player.life, life);
  assert.equal(s.player.midlife.phase, 'fall');
  for (let i = 0; i < HZ; i++) step(1);
  assert.equal(s.player.midlife.phase, 'hall');
  for (let i = 0; i < 3 * HZ; i++) step();
  assert.equal(s.player.life, life);
  assert.equal(s.player.midlife.phase, 'hall');
});

test('missing the shop after a rocket death still respawns on a bounded timer', () => {
  for (const rox of [true, false]) {
    const { s, life, step } = rocketDeath(rox);
    const ticks = Math.round(HZ * (rox ? 3 : 1.5));
    for (let i = 0; i < ticks - 1; i++) step();
    assert.equal(s.player.life, life);
    assert.equal(s.player.alive, false);
    step();
    assert.equal(s.player.life, life + 1);
    assert.equal(s.player.alive, true);
    assert.equal(s.player.midlife, undefined);
  }
});
