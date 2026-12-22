import test from 'node:test';
import assert from 'node:assert/strict';
import { NECK, turnedPoint } from '../gait.mjs';
import { livingRagPose, ragCamera } from '../rag-view.mjs';
import { backflipPose, turnView } from '../trick-hud.mjs';
import { CFG, eyeHeightOf, move, slabOf, spawn } from '../world.mjs';
import { bowlMovement, command } from '../net.mjs';
import { bowlSurface, voyage } from '../bowl-ship.mjs';

const body = {x:3, y:CFG.eyeHeight, z:-4, yaw:0, onGround:true, life:1, ragAmount:1};
const xyz = p => [p.x,p.y,p.z];
const near = (a,b) => assert.ok(Math.hypot(...a.map((v,k) => v-b[k])) < 1e-6, a+' vs '+b);
const at = (pose,point) => turnedPoint(point,...pose.slice(3)).map((v,k) => v+pose[k]);
const axes = (...turn) => ({
  forward:turnedPoint([0,0,1],...turn),
  right:turnedPoint([-1,0,0],...turn),
  up:turnedPoint([0,1,0],...turn),
});

test('the eyes and head follow the actual shoulders, including face up, face down and inverted', () => {
  const p = {...body,onGround:false,y:12};
  for (const turn of [[.6,.2,1.3],[1.1,Math.PI/2,.8],[-1,-Math.PI/2,.4],[0,0,Math.PI]]) {
    const dolls = new Map();
    livingRagPose(dolls,p,0,0,0);
    const ps = dolls.get(0).doll.points;
    const pivot = xyz(ps.pelvis.at);
    for (const pt of Object.values(ps)) {
      const delta = turnedPoint(xyz(pt.at).map((v,k) => v-pivot[k]),...turn);
      ['x','y','z'].forEach((k,i) => { pt.at[k] = pivot[i]+delta[i]; });
    }
    // The crown is a free collision point, not a second source of aim.
    ps.crown.at.x += .3;
    const loose = livingRagPose(dolls,p,0,0,0);
    const torso = loose.blendFrame('torso', 0,0,0,0,0,0);
    near(at(torso,[0,.71,0]),[p.x,p.y-CFG.eyeHeight+.8,p.z]);
    for (const basis of [axes(0,0,0),axes(-2.1,1.3,-.6)]) {
      const shot = ragCamera(loose,p,basis);
      near(shot.head,torso);
      near(xyz(shot.eye),at(torso,[0,1.625,.19]));
      for (const [axis,v] of Object.entries(axes(...turn))) near(shot[axis],v);
    }
  }
});

test('during the blend the head stays on the neck and the eye takes the same flip once', () => {
  for (const t of [0,.1,.5,.85,1]) {
    const p = {...body,ragAmount:t,onGround:false,footTrick:'sideflip',footFrames:10,flipTicks:30};
    const loose = livingRagPose(new Map(),p,0,0,0);
    const start = axes(2.8,-.78,.4);
    const shot = ragCamera(loose,p,start);
    const torso = loose.blendFrame('torso',p.x,0,p.z,.3,.22,.19,shot.neck);
    near(shot.neck,at(torso,[0,NECK,0]));
    near(shot.neck,at(shot.head,[0,NECK,0]));
    if (t === 0) {
      near(xyz(shot.eye),xyz(p));
      for (const [axis,v] of Object.entries(start)) near(shot[axis],v);
    }
    const turn = backflipPose(p,p.y-CFG.eyeHeight);
    const view = turnView(turn,shot.eye,shot);
    const [x,y,z,yaw,pitch,roll] = shot.head;
    const [a,b,c,d,e,,f] = turn(x,y,z,yaw,pitch,1,roll);
    near(xyz(view.eye),at([a,b,c,d,e,f],[0,1.625,.19]));
    for (const [axis,v] of Object.entries(axes(d,e,f))) near(view[axis],v);
  }
});

test('standing up after looking behind a moving ragdoll never reverses the recovery turn', () => {
  const dolls = new Map(), p = {...body,yaw:295};
  let last;
  for (let frame=0; frame<=160; frame++) {
    p.ragAmount = Math.min(1, (160-frame)/36);
    const loose = livingRagPose(dolls,p,8,frame*1000/60,frame/60);
    const shot = ragCamera(loose,p,axes((p.yaw+135)*Math.PI/180,40*Math.PI/180,0));
    if (last && frame>=125) {
      for (const axis of ['forward','right','up']) {
        const dot = shot[axis].reduce((sum,v,k) => sum+v*last[axis][k],0);
        assert.ok(dot > Math.cos(Math.PI/8),axis+' snapped on frame '+frame);
      }
    }
    last = shot;
  }
});

test('the air solver lands at the real floor, even with prone height and a raised platform', () => {
  const dolls = new Map(), p = {...body, onGround:false, y:11};
  const pose = tick => livingRagPose(dolls,p,1,tick*1000/60,tick/60);
  for (let tick=0; tick<20; tick++) pose(tick);
  Object.assign(p,{onGround:true,layoutT:1,proneT:1,limp:true});
  const floor = 3;
  p.y = floor + eyeHeightOf(p);
  for (let tick=20; tick<160; tick++) {
    const shot = ragCamera(pose(tick),p,axes(0,0,0));
    assert.ok(shot.eye.y >= floor+.119 && shot.eye.y < floor+2, 'eye height '+shot.eye.y);
  }
});

test('the focused bowl keeps the held rag input while swimming and drops it on release', () => {
  const course = voyage(Date.UTC(2026,11,13)/1000+21,true);
  const walls = [{...slabOf(14),round:14,ship:true}];
  let p = {...spawn(0),x:0,z:0,y:bowlSurface(course.wash,0,0)+.48,swimming:true,onGround:false};
  const input = rag => bowlMovement(command({seq:1,yaw:0,pitch:0,fwd:0,right:0,buttons:0,rag,fire:true}));
  assert.equal(input(1).rag,undefined);
  assert.equal(input(true).fire,undefined);
  for (let i=0; i<75; i++) {
    p = move(p,input(i<32),[],i/60,walls,false,null,14,null,null,course);
    if (i === 31) assert.ok(p.swimming && p.rag && p.ragAmount === 1);
  }
  assert.ok(!p.rag && !p.ragAmount);
});
