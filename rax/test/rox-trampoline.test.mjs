import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { HZ } from '../world.mjs';
import { Trampoline, BOWL_TRAMPOLINE, TRAMPOLINE } from '../trampoline.mjs';
import { DRAIN_AT, matOpening, voyage } from '../bowl-ship.mjs';

function shot(geometry, overrides = {}) {
  const m = new Match();
  const owner = m.join();
  m.trampoline = new Trampoline([], geometry);
  const r = { x: geometry.x, z: geometry.z, y: geometry.height + 0.05,
    dir: { x: 0.6, y: -0.8, z: 0 }, rox: true, owner, born: m.tick, id: 42, ...overrides };
  m.rockets.push(r);
  return { m, r };
}

for (const geometry of [BOWL_TRAMPOLINE, TRAMPOLINE]) {
  test(`Rox rebounds from the ${geometry.flush ? 'flush' : 'raised'} mat and keeps flying`, () => {
    const { m, r } = shot(geometry);
    const born = r.born;
    m.stepRockets();
    assert.equal(m.rockets[0], r);
    assert.deepEqual(r.dir, { x: 0.6, y: 0.8, z: 0 });
    assert.equal(r.born, born);
    assert.ok(r.y > geometry.height && r.x > geometry.x);
    assert.ok(!m.events.some(e => e.type === 'blast'));
    assert.ok(m.trampoline.active);
    const y = r.y;
    m.stepRockets();
    assert.ok(r.y > y);
    m.tick = born + 3 * HZ + 1;
    m.stepRockets();
    assert.equal(m.rockets.length, 0);
    assert.ok(m.events.some(e => e.type === 'blast'));
  });
}

for (const [state, age] of [['closed', DRAIN_AT], ['partly open', DRAIN_AT + 0.5], ['open', DRAIN_AT + 2]]) {
  test(`Rox respects the ${state} pool cover on the ship clock`, () => {
    const { m, r } = shot(BOWL_TRAMPOLINE);
    m.slab = { ...m.slab, ship: true };
    m.now = () => Date.UTC(2026, 11, 13) + age * 1000;
    const opening = matOpening(voyage(m.now() / 1000).wash.age);
    if (state === 'partly open') assert.ok(opening > 0 && opening < 1);
    else assert.equal(opening, state === 'open' ? 1 : 0);
    m.stepRockets();
    const exposed = state === 'open';
    assert.equal(m.rockets.length, exposed ? 1 : 0);
    assert.equal(r.dir.y > 0, exposed);
    assert.equal(m.trampoline.active, exposed);
    assert.equal(m.events.some(e => e.type === 'blast'), !exposed);
  });
}

test('the court outside the disk and ordinary rockets still explode on impact', () => {
  for (const overrides of [{ x: 3, z: 3 }, { rox: false }]) {
    const { m } = shot(BOWL_TRAMPOLINE, overrides);
    m.stepRockets();
    assert.equal(m.rockets.length, 0);
    assert.ok(m.events.some(e => e.type === 'blast'));
    assert.equal(m.trampoline.active, false);
  }
});

test('a raised mat only reflects shots crossing its top from above', () => {
  const bed = new Trampoline();
  const { x, z, height } = TRAMPOLINE;
  const down = { x: 0, y: -1, z: 0 };
  assert.equal(bed.rocketContact({ x, z, y: height - 0.1 }, down, 0.5), null);
  assert.equal(bed.rocketContact({ x, z, y: height - 0.1 }, { ...down, y: 1 }, 0.5), null);
  assert.equal(bed.rocketContact({ x, z, y: height + 0.3 }, down, 0.2), null);
  bed.heights[24] = 0.2;
  assert.ok(Math.abs(bed.rocketContact({ x, z, y: height + 0.3 }, down, 0.2) - 0.1) < 0.0001);
});
