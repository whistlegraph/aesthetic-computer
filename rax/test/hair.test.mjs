import test from 'node:test';
import assert from 'node:assert/strict';
import { PalHair, hairStyle } from '../hair.mjs';

test('a recorded cut keeps the visible guides through late readback and later motion', () => {
  const hair = new PalHair(null, hairStyle('jeffrey'));
  const pose = (at, yaw) => hair.pose(at, 'origin:1', {x:0,y:1.7,z:0}, yaw, 0, 0);
  pose(10, 0);
  const shown = pose(30, .8).slice();
  const revision = hair.mesh.poseRevision;
  assert.equal(pose(30, .8).poseRevision, revision);
  hair.offsets.fill(.03); // the next GPU result arrived before the tape was sampled
  const frame = hair.record();
  assert.equal(hair.record(), frame);
  assert.ok(frame.offsets.byteLength < shown.byteLength / 10);
  assert.equal(frame.vertices, undefined);
  pose(50, -.4);
  assert.equal(hair.mesh.poseRevision, revision + 1);
  assert.notEqual(hair.record(), frame);
  assert.notDeepEqual(hair.mesh, shown);
  assert.deepEqual(frame.hairMesh(), shown);
  assert.equal(frame.hairMesh(), frame.hairMesh());
  assert.notEqual(frame.hairMesh().buffer, hair.mesh.buffer);
  hair.destroy();
});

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

test("Fifi's yellow afro stays round and clear of the eyes through a turn", () => {
  const style = hairStyle('fifi');
  assert.equal(hairStyle('FiFi'),style);
  assert.equal(hairStyle('fifi2'),null);
  assert.notEqual(style,hairStyle('lenko'));
  const hair = new PalHair(null,style);
  const p = {x:0,y:1.7,z:0};
  hair.pose(10,1,p,0,0,0);
  const turned = hair.pose(40,1,p,1,.3,.1);
  assert.notDeepEqual(turned,style.mesh);
  for (const mesh of [style.mesh,turned]) {
    let left=0, right=0, top=0, yellow=0;
    for (let i=0; i<mesh.length; i+=6) {
      const x=mesh[i], y=mesh[i+1], z=mesh[i+2];
      left=Math.min(left,x);
      right=Math.max(right,x);
      top=Math.max(top,y);
      assert.ok(z<.19 || y>1.66 || Math.abs(x)>.14);
      if (mesh[i+3]>.85 && mesh[i+4]>.75 && mesh[i+5]<.5) yellow++;
    }
    assert.ok(left<-.36 && right>.36 && top>2.1 && top<2.15+style.lift);
    assert.ok(yellow>mesh.length/12);
  }
  assert.deepEqual(hair.pose(60,2,p,0,0,0),style.mesh);
  hair.destroy();
});

test('Reira wears the same cut in pink', () => {
  const pink = hairStyle('Reira'), brown = hairStyle('jeffrey');
  assert.equal(hairStyle('reira'),pink);
  assert.deepEqual(pink.rest,brown.rest);
  // Red leads and blue follows in every lit vertex: pink, not brown or black.
  let lit = 0;
  for (let i=0; i<pink.mesh.length; i+=6) {
    const [r,g,b] = pink.mesh.subarray(i+3,i+6);
    if (r > .3) { lit++; assert.ok(r > b && b > g, `not pink at ${i/6}`); }
  }
  assert.ok(lit > 100);
});

test("AlexF's dark locks swing below the shoulders while the gray mustache stays put", () => {
  const style = hairStyle('AlexF');
  assert.equal(hairStyle('alexf'), style);
  assert.equal(style.hideEyes, true);
  for (const handle of ['alexf2', 'guest:alexf', '@alexf', 'lenko'])
    assert.ok(!hairStyle(handle)?.hideEyes);
  const hair = new PalHair(null, style);
  const {mesh} = style;
  hair.pose(10, 1, {x:0,y:1.7,z:0}, 0, 0, 0);
  const turned = hair.pose(40, 1, {x:0,y:1.7,z:0,vx:6}, .7, 0, 0);
  const tips = new Set(), mustache = new Set();
  for (let i=0; i<mesh.length; i+=6) {
    const [x,y,z,r,g,b] = mesh.subarray(i,i+6);
    if (y < 1.05 && turned[i] !== x) {
      assert.ok(Math.max(r,g,b) < .45);
      tips.add(Math.sign(x));
    }
    if (y > 1.51 && y < 1.62 && z > .14 && r > .4) {
      assert.ok(r === g && g === b);
      assert.deepEqual(turned.subarray(i,i+3), mesh.subarray(i,i+3));
      mustache.add(Math.sign(x));
    }
  }
  assert.deepEqual(tips, new Set([-1,1]));
  assert.deepEqual(mustache, new Set([-1,0,1]));
  hair.destroy();
});
