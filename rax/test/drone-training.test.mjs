import test from 'node:test';
import assert from 'node:assert/strict';
import { Match, AUTO_CLIP } from '../match.mjs';
import { HZ, STAGE_HALF, slabOf, muzzleAt } from '../world.mjs';
import { houseSmg } from '../armory.mjs';
import { TRAINING, TRAINING_GUN } from '../drone-training.mjs';
import { backflipPose } from '../trick-hud.mjs';

function bowl() {
  const m = new Match({random:()=>.5}), seat = m.join(), s = m.seats[seat];
  m.setWalls([{...slabOf(STAGE_HALF),round:STAGE_HALF}]);
  m.setStageScheme('practice');
  m.setObjects([houseSmg({id:TRAINING_GUN,x:0,z:0})]);
  const gun = m.items.get(TRAINING_GUN);
  gun.holder = seat;
  m.stepPracticeDrone();
  assert.equal(m.stageScheme,TRAINING);
  return {m,s,gun,seat};
}

test('the drone dodges an approaching round once per volley and takes actual projectile damage', () => {
  const {m,seat} = bowl(), d = m.practiceDrone;
  const round = {id:1,x:d.x,y:d.y,z:d.z-1,vx:0,vy:0,vz:-20,owner:seat,safeUntil:99,born:m.tick,bounces:0};
  m.bullets = [round];
  m.stepPracticeDrone();
  const last = d.dodgeAt;
  round.vz = 20;
  m.stepPracticeDrone();
  assert.ok(d.dodgeAt > last);
  const side = d.side;
  m.stepPracticeDrone();
  assert.equal(d.side,side);
  Object.assign(round,{x:d.x,y:d.y,z:d.z-.49});
  m.stepBullets();
  assert.equal(d.hp,3);
});

test('rebuilding relocates an unarmed round and each player earns their own constrained finishes', () => {
  const {m,s,gun,seat} = bowl(), second = m.join();
  gun.holder = -1;
  function finish(owner,thrown=false) {
    const d = m.practiceDrone;
    for (let i=0;i<4;i++) m.hitCreature(d,{owner,thrown},{x:1,y:0,z:0});
    assert.equal(m.practiceDrone,null);
    const {rebuild} = m.snapshot().training;
    assert.ok(Math.hypot(d.x-rebuild.x,d.z-rebuild.z)>4);
    m.tick += 3*HZ-1;
    m.stepPracticeDrone();
    assert.equal(m.practiceDrone,null);
    m.tick++;
    m.stepPracticeDrone();
    assert.equal(m.practiceDrone.hp,4);
    assert.equal(m.stageScheme,TRAINING);
  }
  finish(second);
  for(let i=0;i<3;i++) finish(seat);
  assert.deepEqual(s.trainingScore,{round:1,count:0,kills:3});
  finish(seat);
  assert.equal(s.trainingScore.count,0);
  s.player.vx=3;
  finish(seat);finish(seat);finish(seat);
  assert.equal(s.trainingScore.round,2);
  assert.equal(s.trainingScore.count,0);
  finish(seat,true);
  assert.deepEqual(s.trainingScore,{round:3,count:0,kills:8});
  assert.deepEqual(m.snapshot().training.scores[second],{round:0,count:1,kills:1});
  m.setStageScheme('practice');
  m.stepPracticeDrone();
  assert.equal(m.snapshot().training,undefined);
});

test('emptying the SMG dispenses one full pickup beneath the drone', () => {
  const {m,s,gun} = bowl();
  gun.ammo=1;
  m.useItem(s,{use:true});
  assert.equal(gun.ammo,0);
  assert.equal(gun.holder,s.player.seat);
  m.tick+=HZ;
  m.stepPracticeDrone();
  assert.equal(gun.holder,-1);
  assert.equal(gun.ammo,AUTO_CLIP);
  assert.ok(Math.hypot(gun.x-m.practiceDrone.x,gun.z-m.practiceDrone.z)<.1);
  assert.ok(gun.y<m.practiceDrone.y);
  m.stepPracticeDrone();
  assert.equal(m.events.filter(e=>e.type==='trainingSupply').length,1);
});

test('fire during a drop throws a safed loaded gun and a direct hit counts as damage', () => {
  const {m,s,gun} = bowl();
  m.practiceDrone=null; m.balloons=null;
  assert(m.gunSafe);
  const point={x:0,y:1.3,z:2};
  Object.assign(s.player,{x:0,y:1.7,z:0,yaw:0,pitch:0});
  m.targets=[{id:'dummy',box:{xMin:-.8,xMax:.8,yMin:0,yMax:2,zMin:1.6,zMax:2.4},total:0}];
  m.useItem(s,{drop:true,use:true,sight:point});
  assert.equal(gun.ammo,AUTO_CLIP);
  assert.equal(m.bullets.length,0);
  for(let i=0;i<12 && !m.targets[0].total;i++){m.tick++;m.stepItems();}
  assert.equal(m.targets[0].total,30);
});

test('front and side flips move the gun hand about the same hip as the body', () => {
  const {s} = bowl(), p = {...s.player,x:1,y:3,z:0,yaw:6,pitch:12};
  const hand=muzzleAt(p), aim={x:2,y:3,z:15};
  for(const footTrick of ['frontflip','sideflip']){
    const q={...p,footTrick,footFrames:4,flipTicks:12,flipSide:1};
    const transformed=backflipPose(q,p.y-1.7)(hand.x,hand.y,hand.z);
    const h=muzzleAt(q,null,aim), tip=muzzleAt(q,{y:0,z:.3},aim);
    assert.deepEqual([h.x,h.y,h.z],transformed.slice(0,3));
    const dist=Math.hypot(aim.x-h.x,aim.y-h.y,aim.z-h.z);
    for(const k of ['x','y','z']) assert.ok(Math.abs((tip[k]-h[k])/.3-(aim[k]-h[k])/dist)<1e-8);
  }
});
