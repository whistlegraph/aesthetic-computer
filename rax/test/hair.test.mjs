import test from 'node:test';
import assert from 'node:assert/strict';
import { PalHair, restingHair, wearsHair } from '../hair.mjs';

test('the haircut follows the handle across seats and palettes', () => {
  assert.ok(wearsHair({handle:'Jeffrey', seat:2}));
  assert.ok(wearsHair({handle:'jeffrey', seat:1, colors:[0x333333]}));
  assert.ok(!wearsHair({name:'jeffrey', seat:2}));
  assert.ok(!wearsHair({handle:'jeffrey2', colors:[0x333333]}));
  assert.ok(!wearsHair(null));
});

test('WebGL bends the tips, leaves the crown fixed and shares one pose across cameras', () => {
  const hair = new PalHair(null), p = {x:0, y:1.7, z:0, vx:0};
  const base = restingHair().slice();
  assert.ok(base.every(Number.isFinite));
  assert.equal(base.length%18, 0);
  const pose = (t,yaw) => hair.pose(t,'origin:1',p,yaw,0,0);
  pose(10,0);
  p.vx = 5;
  const turn = pose(30,1).slice();
  assert.notDeepEqual(turn,base);
  assert.deepEqual(turn.slice(0,18),base.slice(0,18));
  assert.deepEqual(pose(30,0),turn);
  assert.deepEqual(restingHair(),base);
  p.vx = 0;
  for (let t=50;t<1550;t+=20) pose(t,1);
  const settled = pose(1560,1).slice();
  assert.ok(settled.every((n,i)=>Math.abs(n-base[i]) < .00001));
  assert.deepEqual(hair.pose(1580,'origin:2',p,-2,0,0),base);
  hair.destroy();
});
