import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { vehicleGauge } from '../bike.mjs';
import { Gore } from '../gore.mjs';
import { CFG, HZ } from '../world.mjs';
import { POOL } from '../basement.mjs';
import { Trampoline, TRAMPOLINE } from '../trampoline.mjs';

const inverted = { footTrick: 'sideflip', flipTicks: 30, footFrames: 14, flipSide: 1 };
function land(vy, posture, ground = 'floor') {
  const match = new Match(),
    seat = match.join(),
    p = match.seats[seat].player;
  const x = ground === 'mat' ? TRAMPOLINE.x : 4,
    z = ground === 'mat' ? TRAMPOLINE.z : 0;
  if (ground === 'mat') match.trampoline = new Trampoline();
  if (ground === 'pool') match.walls = [POOL];
  const floor = ground === 'mat' ? TRAMPOLINE.height : ground === 'pool' ? POOL.bottom : 0;
  Object.assign(p, { x, z, y: floor + CFG.eyeHeight + 0.04, vx: 1, vy, vz: 0, onGround: false, ...posture });
  match.input(seat, [{ seq: 1, yaw: 90, pitch: 0, buttons: 0, fwd: 0, right: 0 }]);
  match.step();
  return match;
}

test('a hard inverted landing counts once, replicates an intact corpse and holds the seat for spectating', () => {
  const m = land(-20, inverted),
    snap = m.snapshot(),
    p = snap.players[0],
    receipt = p.landingDeath;
  assert.equal(p.alive, false);
  assert.equal(p.deaths, 1);
  assert.ok(p.respawnAt >= m.tick + 4 * HZ);
  assert.equal(p.footAward, undefined);
  assert.ok(receipt.mph >= 45 && receipt.up < -0.98);
  assert.equal(p.landingHit, undefined);
  assert.deepEqual(m.deaths, [{ seat: 0, attacker: -1, fell: true }]);
  const e = snap.events.find((e) => e.type === 'gib');
  assert.equal(e.kind, 'landing');
  for (const init of [e, { ...JSON.parse(JSON.stringify(receipt)), seat: 0 }]) {
    const gore = new Gore();
    gore.land(init);
    gore.land(init);
    assert.equal(gore.dolls.length, 1);
    assert.equal(gore.gibs.length + gore.spurts.length + gore.drops.length, 0);
    const doll = gore.dolls[0];
    assert.equal(doll.gone.size, 0);
    assert.ok(doll.points.crown.at.y < doll.points.pelvis.at.y);
    for (let i = 0; i < 90; i++) gore.step(1 / HZ, [], 16);
    assert.ok(gore.cameraTargets().some((t) => t.seat === 0 && t.tick === m.tick && t.y >= 0));
  }
  for (let i = 0; i < 4 * HZ; i++) m.step();
  assert.equal(m.seats[0].player.alive, true);
  assert.equal(m.seats[0].player.landingDeath, undefined);
  assert.equal(m.snapshot().players[0].deaths, 1);
});

test('flat hard contact hurts once, soft and upright contacts leave health intact', () => {
  const p = { layout: true, layoutT: 1 },
    m = land(-16, p),
    health = m.seats[0].player.health;
  assert.ok(health > 0 && health < 100);
  for (let i = 0; i < 20; i++) m.step();
  assert.equal(m.seats[0].player.health, health);
  for (const scenario of [
    [-6, inverted],
    [-22, {}],
    [-22, { ...inverted, skyEntry: true }],
    [-22, inverted, 'pool'],
    [-22, inverted, 'mat'],
  ])
    assert.equal(land(...scenario).seats[0].player.health, 100);
});

test('vehicle speed uses 3D velocity for skates, both boards, boat, balloon and drone', () => {
  const p = { alive: true, vx: -3, vy: 4, vz: 0, y: 8 };
  for (const type of [
    { bike: true, monowheel: { type: 'skateboard', skates: true } },
    { bike: true, monowheel: { type: 'monowheel' } },
    { bike: true, monowheel: { type: 'skateboard' } },
    { boat: true },
    { balloon: 0 },
  ])
    assert.deepEqual(vehicleGauge({ ...p, ...type }), { mph: 5 * 2.23694 });
  assert.equal(vehicleGauge(p), null);
  assert.equal(vehicleGauge({ ...p, bike: true }), null);
  assert.equal(vehicleGauge({ ...p, bike: true, alive: false }), null);
  assert.ok(vehicleGauge(p, true).rpm > 0 && vehicleGauge(p, true).feet > 24);
});
