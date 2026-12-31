// 🎆 The New Year's fireworks: a fuse lit by a hand, and the show read off its tick.
import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { FIREWORK, SITES, TUBES, fireworkSeason, fuseEnd, fuseNear, fuseReady, shellsOf, shellAt, starAt, siteTicks, fireworkCues } from '../fireworks.mjs';
import { WALK } from '../bowl-walk.mjs';
import { slabOf, STAGE_HALF, HZ, ICE_BOWL } from '../world.mjs';

const eve = Date.UTC(2026, 11, 31, 20);
function bowl(epoch = eve) {
  const m = new Match();
  m.stageScheme = 'practice';
  m.half = STAGE_HALF;
  m.setWalls([{ ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true }]);
  m.now = () => epoch + m.tick * 1000 / HZ;
  m.phase = 'playing';
  return m;
}
// A body on the deck a step in from site `n`'s fuse, looking at it (`turn` degrees off).
// (This room has the slab alone and no deck to stand on: the body is put back there before each press.)
function stand(m, seat, n, turn = 0) {
  const s = SITES[n], f = fuseEnd(s), p = m.seats[seat].player;
  delete p.skyEntry;
  delete m.seats[seat].entryUntil;
  Object.assign(p, { x: f.x - s.out[0], z: f.z - s.out[1], y: WALK.y + 1.7, vx: 0, vy: 0, vz: 0, yaw: s.yaw * 180 / Math.PI + turn, pitch: 0, onGround: true, alive: true, health: 100 });
  for (const k of ['swimming', 'fell', 'drowned', 'seaTicks', 'respawnAt', 'midlife']) delete p[k];
  return seat;
}
const at = (m, n, turn) => stand(m, m.join(), n, turn);
const press = (m, seat, fields) => m.input(seat, [{ seq: (m.seats[seat].queue.at(-1)?.seq ?? m.seats[seat].ack) + 1, fwd: 0, right: 0, yaw: m.seats[seat].player.yaw, pitch: 0, buttons: 0, ...fields }]);
const use = (m, seat) => { press(m, seat, { use: true }); m.step(); press(m, seat, {}); m.step(); };

test('the season is the turn of the year', () => {
  assert.ok(fireworkSeason(Date.UTC(2026, 11, 31)) && fireworkSeason(Date.UTC(2027, 0, 1, 8)) && fireworkSeason(Date.UTC(2027, 0, 2, 23)));
  assert.ok(!fireworkSeason(Date.UTC(2026, 11, 29)) && !fireworkSeason(Date.UTC(2027, 0, 3)) && !fireworkSeason(Date.UTC(2027, 5, 1)));
  assert.equal(bowl(Date.UTC(2027, 2, 1)).snapshot().fireworks, undefined);
  assert.deepEqual(bowl().snapshot().fireworks, []);
});

test('a hand at a fuse lights it once, and it is loaded again when the show is over', () => {
  const m = bowl(), seat = at(m, 3);
  assert.equal(fuseNear(m.seats[seat].player, { x: SITES[3].out[0], y: 0, z: SITES[3].out[1] }), 3);
  use(m, seat);
  const [[site, lit]] = m.snapshot().fireworks;
  assert.equal(site, 3);
  assert.ok(m.events.some(e => e.type === 'fuse' && e.site === 3 && e.seat === seat));
  for (let i = 0; i < 2 * HZ; i++) m.step();
  use(m, stand(m, seat, 3));
  assert.deepEqual(m.snapshot().fireworks, [[3, lit]], 'a burning fuse is not lit again');
  assert.ok(!fuseReady(m.snapshot().fireworks, 3, m.tick));
  for (let i = 0; i < siteTicks(SITES[3]); i++) m.step();
  assert.deepEqual(m.snapshot().fireworks, []);
  use(m, stand(m, seat, 3));
  assert.equal(m.snapshot().fireworks[0][0], 3);
  assert.ok(m.snapshot().fireworks[0][1] > lit);
});

test('a fuse is lit from beside it, or from a step off by a body turned to it, and not on the ice', () => {
  const m = bowl(), back = at(m, 5, 180), far = at(m, 0);
  Object.assign(m.seats[back].player, { x: m.seats[back].player.x - SITES[5].out[0] * .6, z: m.seats[back].player.z - SITES[5].out[1] * .6 });
  use(m, back);
  Object.assign(m.seats[far].player, { x: 0, z: 0 });
  use(m, far);
  assert.deepEqual(m.snapshot().fireworks, []);
  const ice = bowl(), seat = at(ice, 2);
  ice.setFocusedBowl(ICE_BOWL);
  use(ice, seat);
  assert.equal(ice.snapshot().fireworks, undefined);
});

test('a rocket sends one charge up and a battery nine, each well above the rail', () => {
  for (const s of SITES) {
    const shells = shellsOf(s, 4321);
    assert.equal(shells.length, s.kind === 'rocket' ? 1 : TUBES);
    assert.deepEqual(shells, shellsOf(s, 4321), 'the same lighting is the same show');
    for (const shell of shells) {
      assert.ok(shell.go >= FIREWORK.fuse);
      assert.ok(shell.at[1] - WALK.y > 30, 'it bursts high');
      const start = shellAt(shell, 0), end = shellAt(shell, shell.rise);
      for (let k = 0; k < 3; k++) { assert.ok(Math.abs(start[k] - shell.from[k]) < 1e-9); assert.ok(Math.abs(end[k] - shell.at[k]) < 1e-9); }
      let seen = 0;
      for (let i = 0; i < shell.stars; i++) {
        const star = starAt(shell, i, .8);
        if (!star) continue;
        seen++;
        assert.ok([star.x, star.y, star.z].every(Number.isFinite));
        assert.ok(Math.hypot(star.x - shell.at[0], star.y - shell.at[1], star.z - shell.at[2]) < 60);
      }
      assert.ok(seen > shell.stars / 2);
      assert.equal(starAt(shell, 0, shell.life), null);
    }
  }
});

test('the fuse, each charge leaving and each burst are heard once, in order', () => {
  const cues = fireworkCues([[10, 100]], 0, 100 + siteTicks(SITES[10]));
  assert.equal(cues.length, 1 + 2 * TUBES);
  assert.equal(cues[0].kind, 'fuse');
  assert.equal(cues[1].tick, 100 + Math.round(FIREWORK.fuse * HZ));
  assert.ok(cues.every((c, i) => !i || c.tick >= cues[i - 1].tick));
  assert.deepEqual(fireworkCues([[10, 100]], 100, 100 + HZ), []);
  assert.equal(fireworkCues([[10, 100]], 99, 100).length, 1);
});
