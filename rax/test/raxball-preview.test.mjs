import assert from 'node:assert/strict';
import test from 'node:test';
import { BALL, KICK_REACH, bowlAt, createBowlBall } from '../ball.mjs';
import { BowlPlayback } from '../raxball-playback.mjs';
import { ballLines, trackBall, trackStride } from '../raxball-preview.mjs';
import { CFG, DT, HZ, STAGE_HALF, move, slabOf, spawn } from '../world.mjs';

const dry = Date.UTC(2026,11,13);
const sample = (props = {}) => ({ x:0, y:BALL.r, z:2, vx:0, vy:0, vz:0, wash:0, at:0, roomTick:300,
  panels:{ scheme:'soccer', phase:'play', startedAt:200 }, ...props });
const start = b => {
  const view = new BowlPlayback();
  view.receive(null,b,0,300,0);
  view.frame(b,0,300);
  return view;
};

test('the forecast follows the room for one second over the bank, a bounce and the incoming wash', () => {
  for (const [wash,x,y,vx,vy] of [[0,12.9,3,16,2],[0,1,.45,-1,-7],[9.5,3,.41,5,0]]) {
    const packet = sample({ wash, x, y, vx, vy, z:0 });
    const view = start(packet), saved = structuredClone(view.last);
    const path = trackBall(null,packet,view);
    assert.deepEqual(view.last,saved);
    let step = 0;
    const room = createBowlBall({now:()=>dry+(wash+step*DT)*1000,ballBodies:()=>[]});
    Object.assign(room.ball,packet);
    for (const p of path.forecast) {
      while (step < p.step) { step++; room.step(); }
      for (const [i,k] of ['x','y','z'].entries())
        assert.ok(Math.abs(p.center[i]-room.ball[k])<1e-5, k+' at '+step);
    }
    assert.equal(step,HZ);
    assert.ok(ballLines(path).every(l=>l.length===7 && l.every(Number.isFinite)));
  }
});

test('the amber approach predicts the same footstep and kick as playback without touching live state', () => {
  const packet = sample(), view = start(packet);
  const player = {...spawn(0), x:0, y:CFG.eyeHeight, z:0, vx:0, vy:0, vz:0, onGround:true};
  const input = { yaw:0, fwd:1, right:0, buttons:0 };
  const fixed = [{...slabOf(STAGE_HALF),round:STAGE_HALF}];
  const stride = {player,input,tick:300,objects:[],fixed,half:STAGE_HALF,seaSeconds:dry/1000};
  const saved = structuredClone({packet,stride,last:view.last});
  const approach = trackStride(null,stride);
  const path = trackBall(null,packet,view,approach);
  const contact = path.forecast.find(p=>p.kick);
  assert.ok(contact && contact.step <= .4*HZ);
  assert.ok(ballLines(path).some(l=>l[6]===0xffaa42));
  assert.deepEqual({packet,stride,last:view.last},saved);
  assert.equal(view.pending,null);
  const away = trackStride(null,{...stride,input:{...input,fwd:-1}});
  const ring = ballLines(trackBall(null,packet,view,away));
  assert.equal(ring.length,16);
  assert.ok(ring.every(l=>l[6]===0xd0d4e0 && Math.abs(Math.hypot(l[0]-packet.x,l[2]-packet.z)-KICK_REACH)<1e-6));
  const after = {...stride,player:approach.steps[0],tick:301};
  assert.equal(trackStride(approach,after).steps[0],approach.steps[1]);
  assert.equal(trackStride(approach,{...after,input:away.input}).steps.length,0);
  assert.equal(trackStride(approach,{...after,player:{...after.player,x:.1}}).steps.length,0);
  let body = player;
  for (let i=1; i<=contact.step; i++) {
    body = move(body,input,[],(300+i)*DT,fixed,false,null,STAGE_HALF);
    const hit = view.touch(packet,body,0,i*DT*1000,300+i,80,i);
    if (i<contact.step) assert.equal(hit,undefined);
    else {
      assert.deepEqual(contact.center,[hit.x,hit.y,hit.z]);
      const next = path.forecast.find(p=>p.step>i);
      const flight = bowlAt(hit,(next.step-i)*DT);
      assert.deepEqual(next.center,[flight.x,flight.y,flight.z]);
    }
  }
});

test('debug strokes separate the visible trail, latest packet, pending shot and confirmed arc', () => {
  const packet = sample({vx:4}), view = start(packet);
  let path = trackBall(null,packet,view);
  assert.equal(ballLines(path).length,25,'20 segments and five time marks');
  const foot = {alive:true,x:-.6,y:CFG.eyeHeight,z:2,vx:10,vz:0};
  const shot = view.touch(packet,foot,0,0,300,200,1);
  view.frame(packet,90,305.4);
  path = trackBall(path,packet,view);
  assert.deepEqual(path.server,[0,BALL.r,2]);
  assert.deepEqual(new Set(ballLines(path).map(l=>l[6])),new Set([0x52d9ff,0xffaa42,0xff79db]));
  const echo = sample({...bowlAt(shot,DT),at:190,roomTick:306,
    panels:{...packet.panels,cue:'kick',lastTouch:0}});
  view.receive(packet,echo,200,312,0);
  const shown = view.frame(echo,200,312);
  path = trackBall(path,echo,view);
  assert.deepEqual(path.here,[shown.x,shown.y,shown.z]);
  assert.deepEqual(new Set(ballLines(path).map(l=>l[6])),new Set([0x52d9ff,0x65fa80,0xff79db]));
});

test('the visible trail is bounded and never bridges pauses, phases or serves', () => {
  const packet = sample(), view = start(packet);
  let path;
  for (let i=0; i<=480; i++) {
    view.frame(packet,i*1000/120,300+i/2);
    path = trackBall(path,packet,view);
  }
  assert.equal(path.trail.length,21);
  assert.equal(path.trail[0].at,3000);
  const near = trackStride(null,{player:{x:0,z:1,vx:0,vz:5},input:{}});
  assert.deepEqual(ballLines(trackBall(path,packet,view,near)),[],'no kick hints on a stale packet');
  assert.equal(trackBall(path,null,view),null);
  assert.equal(trackBall(path,sample({panels:{...packet.panels,phase:'drop'}}),view),null);
  const fresh = sample({panels:{...packet.panels,startedAt:540}});
  assert.equal(trackBall(path,fresh,view).trail.length,1);
  view.frame(packet,4300,558);
  assert.equal(trackBall(path,packet,view).trail.length,1);
});
