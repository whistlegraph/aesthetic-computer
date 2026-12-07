import assert from 'node:assert/strict';
import test from 'node:test';
import { coast, impact, powered, pump, turbo } from '../bin/monowheel-probe.mjs';
import { SKATE } from '../skateboard.mjs';

test('DRIVE TODO: a coast from the high bank climbs the opposite transition', { todo: true }, () => {
  assert.ok(coast('monowheel').apex?.height > 0);
});

test('DRIVE TODO: one held transition pump stays within the whole-bank work budget', { todo: true }, () => {
  assert.ok(pump('monowheel').work <= 1.4 * SKATE.legs);
});

test('RIDE TODO: a head-on wall removes stored roll and reports the hard impact', { todo: true }, () => {
  const hit = impact('monowheel', 19);
  assert.ok(hit.mph > 39 && Math.abs(hit.stored) < .1);
});

test('RIDE TODO: a lip landing cannot restore more speed than arrived', { todo: true }, () => {
  const f = powered('monowheel', 19).flight;
  // Allow a full gravity tick between the last airborne sample and contact.
  assert.ok(f.after <= f.incoming + SKATE.gravity / 60 + .1);
});

test('full forward stays finite, airs, and respects the tested coping and wall', () => {
  const run = powered('monowheel');
  assert.ok(run.finite && run.air > 0 && !run.through);
  for (const v of [5, 10, 19]) {
    const hit = impact('monowheel', v);
    assert.ok(hit.body < 1e-8);
    assert.equal(hit.tunnel, false);
  }
});

test('turbo charges at speed and releases during the subsequent coast', () => {
  const b = turbo('monowheel');
  assert.ok(b.on > 0 && b.reset > b.on && b.peak === 1);
});
