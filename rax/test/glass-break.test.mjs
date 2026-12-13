// 🪞 The glass by the mat breaks (glass.mjs, match.mjs): a round breaks it and is spent, the next flies through the
// empty rim, a body walks through it, and it is whole again GLASS_HEAL seconds on, once nobody stands in it.
import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { CFG, HZ, STAGE_HALF, slabOf } from '../world.mjs';
import { GLASS, GLASS_HEAL, glassBoxes, glassAt, glassTeeth, shardsFrom, stepShards, shardMesh } from '../glass.mjs';

const room = () => {
  const m = new Match();
  m.half = STAGE_HALF;
  m.setWalls([{ ...slabOf(STAGE_HALF), round: STAGE_HALF }, ...glassBoxes()]); // (the bare roof's, which a test's world leaves out: world.mjs BARE_STAGE)
  return m;
};
const round = (m, z = GLASS.z - 3, vz = 60) => {
  const b = { x: GLASS.x + 0.5, y: 2, z, vx: 0, vy: 0, vz, owner: -1, born: m.tick, safeUntil: 0, bounces: 0 };
  m.bullets.push(b);
  return b;
};
const steps = (m, n) => { for (let i = 0; i < n; i++) m.step(); };

test('a round breaks the glass and is spent; the next flies through; it is whole again after its time', () => {
  const m = room();
  assert.ok(m.glassBox && m.walls.includes(m.glassBox), 'whole, it is a wall');
  assert.equal(m.snapshot().glassBroken, undefined);
  const first = round(m);
  const events = [];
  const emit = m.emit.bind(m);
  m.emit = (type, e) => { events.push({ type, ...e }); return emit(type, e); };
  steps(m, 12);
  const broke = events.find((e) => e.type === 'glass');
  assert.ok(broke && glassAt(broke.at, 0.2) && broke.dir.z > 0.9, 'the room is told where and which way');
  assert.ok(first.dead || !m.bullets.includes(first), 'the round is spent on it');
  assert.ok(m.glassBrokenAt != null && !m.walls.includes(m.glassBox), 'broken, it is out of the walls');
  assert.equal(m.snapshot().glassBroken, m.glassBrokenAt);
  assert.equal(m.snapshot().glassSafeOff, undefined, 'nothing to aim at while it is broken');
  // The next round goes through the rim.
  const second = round(m);
  steps(m, 5); // (a metre a tick: past the glass, short of the bank)
  assert.ok(second.z > GLASS.z + 1 && !second.bounces, `through the empty rim (${second.z})`);
  assert.equal(events.filter((e) => e.type === 'glass').length, 1);
  // Whole again after GLASS_HEAL seconds: not before, and not on top of a body in the rim.
  m.tick = m.glassBrokenAt + GLASS_HEAL * HZ - 5;
  steps(m, 2);
  assert.ok(m.glassBrokenAt != null, 'not before its time');
  const seat = m.join();
  Object.assign(m.seats[seat].player, { x: GLASS.x, y: CFG.eyeHeight, z: GLASS.z, alive: true, onGround: true });
  m.tick += 10;
  m.healGlass();
  assert.ok(m.glassBrokenAt != null, 'it waits for the body in the rim');
  m.seats[seat].player.z = GLASS.z - 4;
  m.healGlass();
  assert.ok(m.glassBrokenAt == null && m.walls.includes(m.glassBox), 'whole, and a wall again');
  assert.ok(events.some((e) => e.type === 'glassWhole'));
  assert.equal(m.snapshot().glassBroken, undefined);
});

test('with the glass in its sights a seat\'s safety is off; looking away it is as the room has it', () => {
  const m = room(), seat = m.join();
  const p = m.seats[seat].player;
  Object.assign(p, { x: GLASS.x, y: CFG.eyeHeight, z: GLASS.z - 6, yaw: 0, pitch: 0, alive: true });
  m.phase = 'playing';
  assert.equal(m.aimsAtGlass(p), true);
  assert.equal(m.gunSafeFor(seat), false);
  p.yaw = 180;
  assert.equal(m.aimsAtGlass(p), false);
  assert.equal(m.gunSafeFor(seat), m.gunSafe);
  assert.equal(m.gunSafe, true, 'alone in the room, the safety is on');
});

test('the shards fall to the court and lie there, then are gone; the rim keeps its teeth', () => {
  const list = shardsFrom({ x: 0.5, y: 2, z: GLASS.z }, { x: 0, y: 0, z: 1 }, 9);
  assert.ok(list.length >= 60 && list.every((s) => Math.abs(s.x - GLASS.x) <= GLASS.w / 2 && s.y >= 0 && s.y <= GLASS.h));
  assert.ok(list.filter((s) => s.vz > 0).length > list.length * 0.7, 'thrown the way the round was going');
  for (let i = 0; i < 360; i++) stepShards(list, 1 / 60);
  assert.ok(list.every((s) => s.still && s.y < 0.01), 'all lying on the court');
  const mesh = shardMesh(list, { eye: { x: 0, y: 1.7, z: 0 }, horizon: [0.5, 0.6, 0.7], zenith: [0.2, 0.3, 0.6], sun: { x: 0, y: 1, z: 0 } });
  assert.equal(mesh.length, list.length * 18);
  assert.ok(mesh.every(Number.isFinite));
  for (let i = 0; i < 60 * 12; i++) stepShards(list, 1 / 60);
  assert.equal(list.length, 0);
  const teeth = glassTeeth();
  assert.ok(teeth.length % 18 === 0 && teeth.length > 0);
});

test('a body that slams into the glass goes through it: the glass breaks, the room hears who, and one it ends leaves blood both sides', () => {
  const crash = (mph, x = GLASS.x) => {
    const m = room(), seat = m.join(), s = m.seats[seat];
    m.phase = 'playing';
    const before = { ...s.player, x, y: CFG.eyeHeight, z: GLASS.z - 1, vx: 0, vz: mph / 2.236936292, alive: true, onGround: true };
    const p = { ...before, z: GLASS.z - 0.5, vx: 0, vz: 0, landingHit: { mph, up: 0 } };
    s.player = p;
    const stains = [];
    const stain = m.stain.bind(m);
    m.stain = (sx, sz, ...rest) => { stains.push([sx, sz]); return stain(sx, sz, ...rest); };
    m.landBody(s, p, before);
    return { m, seat, p: s.player, stains, events: m.events };
  };
  const walk = crash(13);
  assert.ok(walk.m.glassBrokenAt == null, 'a bump leaves it whole');
  const hard = crash(22);
  const broke = hard.events.find((e) => e.type === 'glass');
  assert.ok(hard.m.glassBrokenAt != null && broke?.by === hard.seat && broke.dir.z > 0.9, 'a slam breaks it, and says whose');
  const dead = crash(70);
  assert.equal(dead.p.alive, false);
  assert.ok(dead.m.glassBrokenAt != null);
  assert.equal(dead.events.find((e) => e.type === 'gib')?.mirror, true);
  assert.ok(dead.stains.length >= 12 && dead.stains.some(([, z]) => z > GLASS.z + 0.5) && dead.stains.some(([, z]) => z < GLASS.z - 0.5), 'blood on both sides of the rim');
  const aside = crash(70, GLASS.x + GLASS.w / 2 + 3);
  assert.ok(aside.m.glassBrokenAt == null && !aside.events.find((e) => e.type === 'gib')?.mirror, 'a slam beside it is not a slam into it');
});
