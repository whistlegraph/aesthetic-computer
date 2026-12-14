import test from 'node:test';
import assert from 'node:assert/strict';
import { dropLines, returnMotion } from '../sea-return.mjs';
import { Sfx } from '../sfx.mjs';

test('lens and breath share one continuous sweep across lives', () => {
  const rest = { focal:1, pull:0, rush:0, bend:0 };
  assert.deepEqual(returnMotion(0), rest);
  assert.ok(returnMotion(.44).focal > 1);
  assert.deepEqual(returnMotion(1), returnMotion(0, 30));
  assert.ok(returnMotion(0, 30).focal < 1);
  assert.equal(returnMotion(0, 30).bend, 1);
  assert.ok(returnMotion(0, 12.5).bend > .5);
  assert.ok(returnMotion(0, 3).bend > .1);
  assert.ok(returnMotion(0, 15).rush < returnMotion(0, 30).rush);
  assert.deepEqual(returnMotion(0, 0), rest);
  assert.deepEqual(returnMotion(0, -1), rest);
});

test('entry streaks move in space and the spire grows from the impact', () => {
  const p = { x:2, y:12, z:-7, seat:2 };
  const air = dropLines(p, .4, -1, 0);
  assert.notDeepEqual(air, dropLines(p, .5, -1, 0));
  assert.ok(air.every(line => line[1] > 8 && line[4] < 15));
  const peak = impact => Math.max(...dropLines(p, 1.8, impact, 0).map(line => line[4]));
  assert.ok(peak(.1) > 6 && peak(.98) < .2);
  const hit = dropLines(p, 1.8, .1, 0);
  assert.ok(hit.every(line => line.every(Number.isFinite) && line[1] >= 0));
  const top = hit.find(line => line[4] > 6);
  assert.ok(Math.hypot(top[3]-p.x, top[5]-p.z) < .1);
});

test('one boom per sky landing, local in the ear and remote in the room', () => {
  const sfx = new Sfx(), heard = [];
  sfx.landingBoom = at => heard.push(at);
  const air = { alive:true, life:3, skyEntry:true, y:20 };
  const ground = { alive:true, life:3, onGround:true, x:3, y:2, z:-1 };
  const frame = players => sfx.otherFalls(players, 0, 100, true);
  frame([air, air]);
  frame([air, ground]);
  frame([ground, ground]);
  frame([ground, ground]);
  assert.deepEqual(heard, [ground, null]);
  frame([{...air, skyEntry:false}, air]);
  frame([ground, {...ground, life:4}]);
  frame([air, air]);
  frame(null);
  frame([ground, ground]);
  assert.equal(heard.length, 2);
});
