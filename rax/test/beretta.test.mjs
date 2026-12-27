// 🔫 The Beretta (beretta.mjs): where it lies, its six rounds, what they do, and Raxcat coming back.
import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { STAGE, STAGE_HALF, ICE_BOWL, HOLIDAY_BOWL, HZ, CFG, roofBoxes, iceSlab } from '../world.mjs';
import { BERETTA, BERETTA_FRAME, BERETTA_SLIDE, BERETTA_GRIP, berettaPose, glances } from '../beretta.mjs';
import { berettaRack, rackFor } from '../armory.mjs';
import { sourceGeometry, sourceFrame } from '../object-language.mjs';
import { Rounds } from '../rounds.mjs';
import { catAt } from '../raxcat.mjs';
import { bowlMovement } from '../net.mjs';

const seeded = n => () => (n = (n * 16807) % 2147483647) / 2147483647;
function bowl(count = 1) {
  const m = new Match();
  m.half = STAGE_HALF;
  m.random = seeded(5);
  m.setStageScheme?.('practice', null, true);
  m.setFocusedBowl(ICE_BOWL);
  m.setWalls(roofBoxes(STAGE_HALF, STAGE, ICE_BOWL));
  m.setObjects(berettaRack().concat(rackFor('east')));
  for (let k = 0; k < count; k++) m.join();
  for (let k = 0; k < 90; k++) m.step();
  return m;
}
const put = (m, seat, x, y, z, more) => Object.assign(m.seats[seat].player, { x, y, z, vx: 0, vy: 0, vz: 0, onGround: y < 1.8, skyEntry: undefined, ...more });
const take = (m, seat = 0) => { const it = m.items.get(BERETTA.id); Object.assign(it, { holder: seat, justGrabbed: false }); return it; };
const steps = (m, n, each) => { const seen = []; let last = m.eventId; for (let k = 0; k < n; k++) { m.step(); each?.(k); for (const e of m.events) if (e.id > last) seen.push(e); last = m.eventId; } return seen; };

test('the three parts compile, move with the shot and the loading, and keep the muzzle still', () => {
  for (const source of [BERETTA_FRAME, BERETTA_SLIDE, BERETTA_GRIP]) {
    const g = sourceGeometry({ name: 'b', source });
    assert.equal(g.source, source, 'nothing refitted it');
    const at = t => [...sourceFrame(g, t).vertices];
    const rest = at(0);
    assert.ok(rest.length && rest.every(Number.isFinite));
    for (const t of [1, 3]) at(t).forEach((v, i) => assert.ok(Math.abs(v - rest[i]) < 1e-6, 'home again after a shot and after loading'));
    assert.notDeepEqual(at(2.5), rest);
  }
  const slide = sourceGeometry({ name: 'b', source: BERETTA_SLIDE }), back = t => Math.min(...sourceFrame(slide, t).boxes.map(b => b.z - b.d / 2));
  assert.ok(back(0) - back(.5) > .08 && back(0) - back(2.4) > .08, 'thrown back by a shot, held back while it is empty');
  assert.equal(berettaPose(-1), 0); assert.equal(berettaPose(BERETTA.cycle / 2), .5); assert.equal(berettaPose(0, .5), 2.5); assert.equal(berettaPose(9999), 0);
});

test('it is the only thing on the ice to pick up, and only on the plate of the maypole', () => {
  const m = bowl();
  assert.deepEqual([...m.items.keys()], [BERETTA.id]);
  const it = m.items.get(BERETTA.id);
  assert.ok(Math.abs(it.y - BERETTA.shelf) < .02 && it.ammo === 6);
  put(m, 0, 0, CFG.eyeHeight, .7); steps(m, 60);
  assert.equal(it.holder, -1, 'not from the ground');
  put(m, 0, 0, 19.91, 0, { onGround: false, pole: { spin: 0, turn: 0, top: 38, facing: 1 } });
  steps(m, 30, () => put(m, 0, 0, 19.91, 0, { onGround: false, pole: { spin: 0, turn: 0, top: 38, facing: 1 } }));
  assert.equal(it.holder, 0, 'from the handstand');
  m.setFocusedBowl(HOLIDAY_BOWL); m.setObjects(berettaRack());
  assert.equal(m.items.size, 0);
});

test('six rounds, then it loads itself, and X lets go of it', () => {
  const m = bowl(), it = take(m), s = m.seats[0];
  put(m, 0, 5, CFG.eyeHeight, 5, { yaw: 0, pitch: 20 });
  let shots = 0;
  for (let k = 0; k < 6; k++) { m.useItem(s, { use: true }); m.useItem(s, { use: true }); shots += m.events.filter(e => e.type === 'shot' && e.tick === m.tick).length; steps(m, Math.round(HZ * BERETTA.interval)); }
  assert.equal(shots, 6); assert.equal(it.ammo, 0); assert.ok(it.reloadUntil > m.tick);
  m.useItem(s, { use: true }); assert.equal(it.holder, 0, 'an empty one is not thrown');
  steps(m, Math.ceil(HZ * BERETTA.reload)); assert.equal(it.ammo, 6);
  m.useItem(s, { drop: true }); assert.equal(it.holder, -1);
  steps(m, 90); assert.ok(it.y >= -.05 && it.y < 1, 'it lies on the ice: ' + it.y);
  put(m, 0, -9, CFG.eyeHeight, -9);
  steps(m, HZ * 17); assert.ok(Math.abs(it.y - BERETTA.shelf) < .02 && it.x === 0, 'and goes back up the maypole');
});

const duel = (y = CFG.eyeHeight, pitch = -6) => {
  const m = bowl(2); take(m);
  m.cat = null; m.catBack = Infinity;
  const aim = () => { put(m, 0, 6, CFG.eyeHeight, -4, { yaw: 0, pitch }); put(m, 1, 6, y, 0); };
  const shoot = () => { aim(); m.useItem(m.seats[0], { use: true }); return steps(m, 16); };
  return { m, shoot, b: () => m.seats[1].player };
};

test('three rounds to the body end somebody on the ice, and each shoves', () => {
  const { m, shoot, b } = duel(), left = [];
  m.seats[1].player.health = 100;
  for (let n = 0; n < 2; n++) {
    const seen = shoot();
    left.push(b().health);
    assert.ok(seen.some(e => e.type === 'slugbump' && e.seat === 1) && seen.some(e => e.type === 'hit' && e.dmg === BERETTA.body), seen.map(e => e.type).join());
    assert.ok(b().alive && b().z > .05);
  }
  assert.deepEqual(left, [66, 32]);
  const seen = shoot();
  assert.ok(!b().alive && b().gibbed);
  assert.ok(seen.some(e => e.type === 'gib' && e.seat === 1 && e.attacker === 0));
  steps(m, 400);
  assert.ok(b().alive && b().health === 100, 'and stands again');
});

test('one to the head does it, and no count ends the ice', () => {
  const { m, shoot, b } = duel(CFG.eyeHeight, 0);
  m.seats[0].player.score = 50;
  const put1 = m.damage; let hurt = 0; m.damage = function (...a) { hurt++; return put1.apply(this, a); };
  b().health = 100;
  const seen = shoot();
  assert.ok(hurt === 1 && seen.some(e => e.type === 'headshot'), seen.map(e => e.type).join());
  assert.ok(!b().alive); assert.notEqual(m.phase, 'finished');
});

test('a body still arriving is shoved and not hurt', () => {
  const { m, b } = duel(), step = m.projectileContact;
  put(m, 0, 6, CFG.eyeHeight, -4, { yaw: 0, pitch: -6 }); put(m, 1, 6, CFG.eyeHeight, 0, { health: 100 });
  m.projectileContact = function (...x) { const hit = step.apply(this, x); if (hit?.body) hit.body.skyEntry = { drop: 1 }; return hit; };
  m.useItem(m.seats[0], { use: true });
  const seen = steps(m, 16);
  assert.ok(seen.some(e => e.type === 'slugbump')); assert.equal(b().health, 100);
});

test('a holder who is ended lets go of it', () => {
  const { m } = duel();
  m.damage(0, 100, 1); steps(m, 3);
  assert.equal(m.items.get(BERETTA.id).holder, -1);
});

test('Raxcat is shot, comes apart, and is found again whole', () => {
  const m = bowl(); take(m);
  const c = catAt(m.cat), p = m.seats[0].player;
  const at = { x: c.x + 4, z: c.z };
  put(m, 0, at.x, CFG.eyeHeight, at.z);
  const d = { x: c.x - p.x, y: c.y + .26 - p.y, z: c.z - p.z }, r = Math.hypot(d.x, d.y, d.z);
  p.yaw = Math.atan2(d.x, d.z) * 180 / Math.PI; p.pitch = Math.asin(d.y / r) * 180 / Math.PI;
  m.useItem(m.seats[0], { use: true, sight: { x: c.x, y: c.y + .26, z: c.z } });
  const seen = steps(m, 20), hit = seen.find(e => e.type === 'catgib');
  assert.ok(hit && hit.attacker === 0, seen.map(e => e.type).join());
  assert.equal(m.cat, null); assert.equal(m.snapshot().cat, undefined);
  const later = steps(m, HZ * BERETTA.back + 5);
  assert.ok(later.some(e => e.type === 'catback') && m.cat && m.snapshot().cat);
  const back = catAt(m.cat); assert.ok(Math.hypot(back.x, back.z) < 13.1 && back.y < .01);
});

test('its rounds are spent where they strike squarely, and glance on slower', () => {
  const up = { x: 0, y: 1, z: 0 };
  assert.equal(glances({ bounces: 0 }, { x: 0, y: -1, z: 0 }, up), null);
  assert.equal(glances({ bounces: 0 }, { x: .98, y: -.199, z: 0 }, up), BERETTA.keep);
  assert.equal(glances({ bounces: BERETTA.bounces }, { x: .98, y: -.199, z: 0 }, up), null);
  // The page flies the same round as the room does.
  const m = bowl(); take(m); m.cat = null; m.catBack = Infinity;
  put(m, 0, 5, CFG.eyeHeight, 0, { yaw: 90, pitch: -9 });
  const rounds = new Rounds(), t0 = 1000, p = { ...m.seats[0].player }, muzzle = m.items.get(BERETTA.id).muzzle;
  rounds.fire(p, t0, muzzle, 190, [], null, null, iceSlab, BERETTA);
  m.useItem(m.seats[0], { use: true });
  for (let k = 1; k <= 18; k++) {
    m.step();
    const mine = rounds.step(t0 + k * 1000 / HZ, [], 0, m.half, m.open, iceSlab)[0], room = m.bullets[0];
    if (!room || !mine) continue;
    assert.ok(Math.hypot(mine.x - room.x, mine.y - room.y, mine.z - room.z) < 1.4, `${k}: ${mine.x},${mine.y} ${room.x},${room.y}`);
    if (k === 18) assert.ok(Math.hypot(room.vx, room.vy, room.vz) < BERETTA.speed * .6, 'slower after the ice');
  }
});

test('only the ice lets a hand through', () => {
  const c = { seq: 1, use: true, sight: { x: 1, y: 2, z: 3 } };
  assert.equal(bowlMovement(c).use, undefined);
  assert.equal([c].map(bowlMovement)[0].use, undefined);
  assert.equal(bowlMovement(c, true).use, true);
});
