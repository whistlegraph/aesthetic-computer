// 🪞 The glass by the mat breaks (glass.mjs, match.mjs): a round breaks it and is spent, the next flies through the
// empty rim, a body walks through it, and it is whole again GLASS_HEAL seconds on, once nobody stands in it.
import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { CFG, HZ, STAGE_HALF, slabOf } from '../world.mjs';
import { GLASS, GLASS_STANDS, GLASS_HEAL, glassBoxes, glassAt, glassNormal as N, glassDistance, glassTeeth, shardsFrom, stepShards, shardMesh } from '../glass.mjs';
// (The glass stands turned on the court: `out(d, u)` is the place `d` metres out from its north face and `u` along it from its middle.)
const out = (d, u = 0) => ({ x: GLASS.x + N.x * d + N.z * u, z: GLASS.z + N.z * d - N.x * u });

const room = () => {
  const m = new Match();
  m.half = STAGE_HALF;
  m.setWalls([{ ...slabOf(STAGE_HALF), round: STAGE_HALF }, ...glassBoxes()]); // (the bare roof's, which a test's world leaves out: world.mjs BARE_STAGE)
  return m;
};
const round = (m) => {
  const b = { ...out(-3, 0.5), y: 2, vx: N.x * 60, vy: 0, vz: N.z * 60, owner: -1, born: m.tick, safeUntil: 0, bounces: 0 };
  m.bullets.push(b);
  return b;
};
const steps = (m, n) => { for (let i = 0; i < n; i++) m.step(); };

test('a round breaks the glass and is spent; the next flies through; it is whole again after its time', { skip: !GLASS_STANDS }, () => {
  const m = room();
  assert.ok(m.glassBox?.length && m.walls.some((b) => b.glass), 'whole, it is a wall');
  assert.equal(m.snapshot().glassBroken, undefined);
  const first = round(m);
  const events = [];
  const emit = m.emit.bind(m);
  m.emit = (type, e) => { events.push({ type, ...e }); return emit(type, e); };
  steps(m, 12);
  const broke = events.find((e) => e.type === 'glass');
  assert.ok(broke && glassAt(broke.at, 0.2) && broke.dir.x * N.x + broke.dir.z * N.z > 0.9, 'the room is told where and which way');
  assert.ok(first.dead || !m.bullets.includes(first), 'the round is spent on it');
  assert.ok(m.glassBrokenAt != null && !m.walls.some((b) => b.glass), 'broken, it is out of the walls');
  assert.equal(m.snapshot().glassBroken, m.glassBrokenAt);
  assert.equal(m.snapshot().glassSafeOff, undefined, 'nothing to aim at while it is broken');
  // The next round goes through the rim.
  const second = round(m);
  steps(m, 5); // (a metre a tick: past the glass, short of the bank)
  assert.ok(glassDistance(second.x, second.z) > 1 && !second.bounces, `through the empty rim (${glassDistance(second.x, second.z)})`);
  assert.equal(events.filter((e) => e.type === 'glass').length, 1);
  // Whole again after GLASS_HEAL seconds: not before, and not on top of a body in the rim.
  m.tick = m.glassBrokenAt + GLASS_HEAL * HZ - 5;
  steps(m, 2);
  assert.ok(m.glassBrokenAt != null, 'not before its time');
  const seat = m.join();
  Object.assign(m.seats[seat].player, { ...out(0), y: CFG.eyeHeight, alive: true, onGround: true });
  m.tick += 10;
  m.healGlass();
  assert.ok(m.glassBrokenAt != null, 'it waits for the body in the rim');
  Object.assign(m.seats[seat].player, out(-4));
  m.healGlass();
  assert.ok(m.glassBrokenAt == null && m.walls.some((b) => b.glass), 'whole, and a wall again');
  assert.ok(events.some((e) => e.type === 'glassWhole'));
  assert.equal(m.snapshot().glassBroken, undefined);
});

test('with the glass in its sights a seat\'s safety is off; looking away it is as the room has it', { skip: !GLASS_STANDS }, () => {
  const m = room(), seat = m.join();
  const p = m.seats[seat].player;
  const facing = Math.atan2(N.x, N.z) * 180 / Math.PI; // (the yaw that looks square at it from its south)
  Object.assign(p, { ...out(-6), y: CFG.eyeHeight, yaw: facing, pitch: 0, alive: true });
  m.phase = 'playing';
  assert.equal(m.aimsAtGlass(p), true);
  assert.equal(m.gunSafeFor(seat), false);
  p.yaw = facing + 180;
  assert.equal(m.aimsAtGlass(p), false);
  assert.equal(m.gunSafeFor(seat), m.gunSafe);
  assert.equal(m.gunSafe, true, 'alone in the room, the safety is on');
});

test('the shards fall to the court and lie there, then are gone; the rim keeps its teeth', () => {
  const list = shardsFrom({ ...out(0, 0.5), y: 2 }, { x: N.x, y: 0, z: N.z }, 9);
  assert.ok(list.length >= 60 && list.every((s) => glassAt(s, 0.1)), 'out of the pane');
  assert.ok(list.filter((s) => s.vx * N.x + s.vz * N.z > 0).length > list.length * 0.7, 'thrown the way the round was going');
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

test('a body that slams into the glass goes through it: the glass breaks, the room hears who, and one it ends leaves blood both sides', { skip: !GLASS_STANDS }, () => {
  const crash = (mph, along = 0) => {
    const m = room(), seat = m.join(), s = m.seats[seat];
    m.phase = 'playing';
    const v = mph / 2.236936292;
    const before = { ...s.player, ...out(-1, along), y: CFG.eyeHeight, vx: N.x * v, vz: N.z * v, alive: true, onGround: true };
    const p = { ...before, ...out(-0.5, along), vx: 0, vz: 0, landingHit: { mph, up: 0 } };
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
  assert.ok(hard.m.glassBrokenAt != null && broke?.by === hard.seat && broke.dir.x * N.x + broke.dir.z * N.z > 0.9, 'a slam breaks it, and says whose');
  const dead = crash(70);
  assert.equal(dead.p.alive, false);
  assert.ok(dead.m.glassBrokenAt != null);
  assert.equal(dead.events.find((e) => e.type === 'gib')?.mirror, true);
  assert.ok(dead.stains.length >= 12 && dead.stains.some(([x, z]) => glassDistance(x, z) > 0.5) && dead.stains.some(([x, z]) => glassDistance(x, z) < -0.5), 'blood on both sides of the rim');
  const aside = crash(70, GLASS.w / 2 + 3);
  assert.ok(aside.m.glassBrokenAt == null && !aside.events.find((e) => e.type === 'gib')?.mirror, 'a slam beside it is not a slam into it');
});
