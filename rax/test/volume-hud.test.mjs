import assert from 'node:assert/strict';
import test from 'node:test';
import { VolumeHud } from '../presentation.mjs';

test('mixer notifications animate from the current value and space the directional ticks', () => {
  const hud = new VolumeHud();
  hud.update({percent: 40, muted: false}, 0);
  assert.deepEqual(hud.frame(0), {percent: 40, muted: false, blink: false, tick: 0});
  hud.update({percent: 50, muted: false}, 10);
  const rising = hud.frame(40);
  assert.ok(rising.percent > 40 && rising.percent < 50);
  assert.equal(rising.tick, 1);
  assert.equal(rising.blink, true);
  hud.update({percent: 36, muted: false}, 40);
  assert.equal(hud.frame(41).percent, rising.percent);
  assert.equal(hud.frame(55).tick, 0);
  assert.equal(hud.frame(100).tick, -1);
  assert.equal(hud.frame(450).percent, 36);
  assert.equal(hud.frame(451).blink, false);
  hud.reset();
  assert.equal(hud.frame(600), null);
  hud.update({percent: 20, muted: true}, 605);
  assert.equal(hud.frame(610).tick, 0);
});
