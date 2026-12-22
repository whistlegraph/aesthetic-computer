import test from 'node:test';
import assert from 'node:assert/strict';
import { STEPS } from '../sky.mjs';
import { skyDome, ROCKET_SKY } from '../sky-dome.mjs';
import { rgb } from '../paint.mjs';
import { HZ } from '../world.mjs';
import { rocketLights } from '../rocket-show.mjs';

test('a window keeps the sky on each side without rebuilding either dome',()=>{
  const daylight=skyDome(STEPS/2,true), yard=skyDome(Math.round(.785*STEPS),false);
  assert.notEqual(yard,daylight);
  assert.equal(skyDome(STEPS/2,true),daylight);
  assert.equal(skyDome(Math.round(.785*STEPS),false),yard);
});

test('Rocket Fight fades into a starry copper sky and restores the bowl after the result', () => {
  const noon = STEPS / 2;
  const duel = {kind:'rocket', startedAt:0, holders:[0,1]};
  const active = rocketLights(duel, HZ, [], [], false, 0);
  const finished = rocketLights({...duel, result:{endedAt:180}}, 180 + HZ * 2.4, [], [], false);
  assert.equal(active.open, 1);
  assert.equal(finished.open, 0);
  const ordinary = skyDome(noon, true);
  const copy = ordinary.map(layer => layer.slice());
  assert.equal(skyDome(noon, true, 0), ordinary);
  const half = skyDome(noon, true, .5);
  const fight = skyDome(noon, true, active.open);
  assert.equal(skyDome(noon, true, 1), fight);
  assert.equal(fight.length, 3);
  assert.ok(fight.every(layer => layer.length % 18 === 0 && layer.every(Number.isFinite)));
  assert.equal(fight[0].length, ordinary[0].length);
  assert.ok(fight[1].length > ordinary[1].length);
  assert.deepEqual(fight[2], ordinary[2]);
  const copper = rgb(ROCKET_SKY.horizon);
  assert.ok(copper[0] > copper[1] && copper[1] > copper[2]);
  let horizon = 0, overhead = 0;
  for (let i = 0; i < fight[0].length; i += 6) {
    const y = fight[0][i + 1];
    if (Math.abs(y) < .001) {
      horizon++;
      for (let j = 0; j < 3; j++) {
        const k = i + 3 + j;
        assert.ok(Math.abs(fight[0][k] - copper[j]) < .00001);
        assert.ok(Math.abs(half[0][k] - (ordinary[0][k] + copper[j]) / 2) < 1 / 255);
      }
    }
    if (y > 2300) {
      overhead++;
      assert.ok(fight[0][i + 5] < .15);
      assert.ok(fight[0][i + 5] > fight[0][i + 3]);
    }
  }
  assert.ok(horizon && overhead);
  assert.deepEqual(ordinary, copy);
  assert.deepEqual(skyDome(noon, true, finished.open), copy);
});
