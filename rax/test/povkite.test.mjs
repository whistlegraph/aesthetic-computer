import test from 'node:test';
import assert from 'node:assert/strict';
import { browserModules } from '../browser-modules.mjs';
import { BEATS, DEVICE, deviceOver, deviceStep } from '../device.mjs';
import { turnedPoint } from '../gait.mjs';
import { model } from '../paint.mjs';
import { drawPovkite, drawKitePocket, kiteFlight, kiteReach, POVKITE } from '../povkite.mjs';

const pocket = POVKITE.pocket, eye = [0,1.7,0], look = [0,0,1], left = [1,0,0];
const over = deviceOver({x:0,y:eye[1],z:0},look);
const lens = [-.62,2.38,-2.32];
const pose = (out, extra) => kiteFlight({ out, pocket, eye, look, left, over, lens,
  forward:look, wave:0, own:false, hand:{x:.25,y:1.4,z:.35}, ...extra });
const gap = (a,b) => Math.hypot(...a.map((v,i) => v-b[i]));

test('the glove meets the pocket, raises the sail, then releases it before the view moves', () => {
  assert.ok(browserModules.includes('povkite'));
  const reach = out => kiteReach(out,pocket,eye,look,left);
  assert.equal(reach(0).weight, 0);
  assert.ok(gap(reach(.14).to,pocket) < .13);
  assert.equal(reach(.3).grasp,true);
  assert.equal(reach(DEVICE.eye).grasp,false);
  assert.equal(reach(1).weight,0);
  assert.deepEqual(pose(0).at, pocket);
  assert.equal(pose(0).scale,0);
  assert.equal(pose(.25).open,0);
  const up = pose(DEVICE.eye);
  assert.equal(up.open,1);
  assert.ok(up.at[0]>0 && up.at[2]>.5);
  assert.ok(turnedPoint([0,0,-1],up.yaw,up.pitch,up.roll)[2]<-.94, 'the webcam looks back at you');
  assert.ok(gap(pose(BEATS.climb[1]).at,[over.x,over.y,over.z]) < 1e-8);
  assert.deepEqual(pose(1).at,lens);
  assert.equal(pose(1).hidden,false);
  assert.equal(pose(1,{own:true}).hidden,true);
});

test('the camera meets the actual view and the sail can rock without changing aim', () => {
  for (const yaw of [0,.7,-2.4]) for (const pitch of [-1.48,0,1.48]) {
    const forward = turnedPoint([0,0,-1],yaw,pitch);
    for (const wave of [-1,0,1]) {
      const fly = pose(1,{forward,wave});
      assert.ok(gap(forward,turnedPoint([0,0,-1],fly.yaw,fly.pitch,fly.roll)) < 1e-8);
      assert.deepEqual(pose(.85,{own:true,forward,wave}).at,lens);
    }
  }
  const opts = {rate:POVKITE.rate};
  assert.equal(deviceStep(0,1,1,opts),1);
  assert.equal(deviceStep(1,0,1,opts),0);
  assert.equal(deviceStep(.1,1,0,{...opts,still:true}),1);
  assert.equal(deviceStep(.9,0,0,{...opts,still:true}),0);
});

test('the folded kite fits its pocket and opens to a half-metre span', () => {
  const span = geometry => {
    assert.ok(geometry.length && geometry.every(Number.isFinite));
    const xs = geometry.filter((_,i) => i%6===0);
    return Math.max(...xs)-Math.min(...xs);
  };
  const mesh = open => model(m => drawPovkite(m,open,0x69bfff));
  assert.ok(span(mesh(0))*pose(.25).scale < span(model(drawKitePocket)));
  assert.ok(span(mesh(1))>.5 && span(mesh(1))<.6);
});
