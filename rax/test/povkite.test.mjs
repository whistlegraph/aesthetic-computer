import test from 'node:test';
import assert from 'node:assert/strict';
import { browserModules } from '../browser-modules.mjs';
import { BEATS, DEVICE, deviceOver, deviceStep } from '../device.mjs';
import { turnedPoint } from '../gait.mjs';
import { model } from '../paint.mjs';
import { drawPovkite, drawKitePocket, kiteFlight, kiteReach, kiteWind, kiteDrift, kiteString, POVKITE } from '../povkite.mjs';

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

test('the sail banks around the actual camera ray', () => {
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

test('the lens wanders and banks gently, then steadies at full zoom', () => {
  const at = (t, zoom = 1, trail = 0, span = POVKITE.near) => kiteDrift(kiteWind(t, 2), span, zoom, trail);
  const samples = Array.from({length:601}, (_,i) => at(i / 60));
  assert.notDeepEqual(kiteWind(1, 2), kiteWind(1, 3));
  for (const [key,limit] of [['side', .15], ['rise', .085], ['roll', .031]]) {
    const values = samples.map(p => p[key]);
    assert.ok(Math.min(...values) < -.5*limit && Math.max(...values) > .5*limit);
    assert.ok(values.every((v,i) => Math.abs(v) <= limit && (!i || Math.abs(v-values[i-1]) < limit/30)));
    assert.equal(Math.abs(at(3, 2.5, 1)[key]), 0);
    assert.ok(Math.abs(at(3, 1.6)[key]) < Math.abs(at(3)[key]));
  }
  assert.ok(Math.abs(at(3, 1, 0, 12).side) > Math.abs(at(3).side));
  assert.ok(at(3, 1, -1).roll < at(3).roll && at(3).roll < at(3, 1, 1).roll);
});

test('the fine string bows and ripples between two fixed knots', () => {
  const from = [0,1,0], to = [0,2,3];
  const line = kiteString(from, to, kiteWind(1, 0));
  const centre = (line.length-1)/2;
  assert.deepEqual(line[0], from);
  assert.deepEqual(line.at(-1), to);
  assert.ok(line[centre][1] > 1.2 && line[centre][1] < 1.5);
  assert.notEqual(line[centre][0], kiteString(from,to,kiteWind(4,0))[centre][0]);
  assert.ok(kiteString(from, to, null).every(p => p[0] === 0));
  assert.ok(kiteString([0,0,0],[0,0,4],null,0).every(p => p[1] >= 0));
  assert.ok(kiteString(from, from, kiteWind(2,0)).flat().every(Number.isFinite));
  assert.ok(POVKITE.thread > 0 && POVKITE.thread <= .0032/2);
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
