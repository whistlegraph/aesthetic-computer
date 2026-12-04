import test from 'node:test';
import assert from 'node:assert/strict';
import { newRig, stepRig, standOf } from '../gait.mjs';
import { CFG, eyeHeightOf, HZ, move, spawn } from '../world.mjs';

test('running into a slide puts one foot forward along travel and smoothly transfers weight back', () => {
  for (const input of [{fwd:1}, {fwd:-1}, {right:1}, {right:-1}]) {
    let p = {...spawn(0),x:0,z:0,yaw:0}, now = 0;
    const rig = newRig(p, now);
    function step(buttons) {
      p = move(p, {yaw:0,pitch:0,fwd:0,right:0,...input,buttons}, [], 0, [], false, null, 128);
      now += 1000/HZ;
      stepRig(rig,p,now);
      return standOf(rig,p,p.y-CFG.eyeHeight,now,0,false,p.y-eyeHeightOf(p));
    }
    for (let i=0;i<25;i++) step(0);
    step(2);
    assert.equal(p.footTrick,'slide');
    assert(rig.slide>0 && rig.slide<.6);
    let body;
    for (let i=0;i<14;i++) body=step(2);
    assert(rig.slide>.96);
    const travel = l => (l.ankle[0]-l.hip[0])*rig.slideX + (l.ankle[2]-l.hip[2])*rig.slideZ;
    const along = body.legs.map(travel).sort((a,b)=>b-a);
    assert(along[0]>.4 && along[1]<.02, 'one shoe leads, the other tucks');
    assert(Math.max(...body.legs.map(l=>l.ankle[1]-p.y+eyeHeightOf(p))) < .17, 'both shoes skim the ground');
    assert(Math.abs(rig.tilt)>.075);
    step(0);
    assert(rig.slide>.5 && rig.slide<.95);
    for (let i=0;i<36;i++) step(0);
    assert.equal(rig.slide,0);
  }
});
