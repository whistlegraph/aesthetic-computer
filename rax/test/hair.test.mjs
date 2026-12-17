import test from 'node:test';
import assert from 'node:assert/strict';
import { PalHair, hairStyle } from '../hair.mjs';

test('Lenko and Jeffrey share a cut, with distinct colors and independent motion', () => {
  const black = hairStyle('Lenko'), brown = hairStyle('jeffrey');
  assert.equal(hairStyle('lenko'),black);
  assert.equal(hairStyle('Jeffrey'),brown);
  for (const id of [null, undefined, 'lenko2', 'jeffrey2']) assert.equal(hairStyle(id),null);
  assert.deepEqual(black.rest,brown.rest);
  assert.equal(black.mesh.length,brown.mesh.length);
  assert.ok(black.mesh.every((v,i) => i%6 < 3 ? v === brown.mesh[i] : v >= 0 && v < .3));
  assert.ok(brown.mesh.some((v,i) => i%6 === 3 && v > .3));

  const a = new PalHair(null,black), b = new PalHair(null,brown);
  const p = {x:0,y:1.7,z:0};
  a.pose(10,1,p,0,0,0);
  b.pose(10,2,p,0,0,0);
  a.pose(30,1,p,1,0,0);
  assert.notDeepEqual(a.offsets,b.offsets);
  assert.deepEqual(b.mesh,brown.mesh);
  b.pose(30,2,p,1,0,0);
  assert.deepEqual(a.offsets,b.offsets);
  a.destroy();
  b.destroy();
});

test('WebGL bends the tips, leaves the crown fixed and shares one pose across cameras', () => {
  const style = hairStyle('jeffrey');
  const hair = new PalHair(null,style), p = {x:0, y:1.7, z:0, vx:0};
  const base = style.mesh.slice();
  assert.ok(base.every(Number.isFinite));
  assert.equal(base.length%18, 0);
  const pose = (t,yaw) => hair.pose(t,'origin:1',p,yaw,0,0);
  pose(10,0);
  p.vx = 5;
  const turn = pose(30,1).slice();
  assert.notDeepEqual(turn,base);
  assert.deepEqual(turn.slice(0,18),base.slice(0,18));
  assert.deepEqual(pose(30,0),turn);
  assert.deepEqual(style.mesh,base);
  p.vx = 0;
  for (let t=50;t<1550;t+=20) pose(t,1);
  const settled = pose(1560,1).slice();
  assert.ok(settled.every((n,i)=>Math.abs(n-base[i]) < .00001));
  assert.deepEqual(hair.pose(1580,'origin:2',p,-2,0,0),base);
  hair.destroy();
});
