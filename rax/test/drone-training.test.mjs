import test from 'node:test';
import assert from 'node:assert/strict';
import { Match, AUTO_CLIP } from '../match.mjs';
import { HZ, STAGE, STAGE_HALF, slabOf, muzzleAt } from '../world.mjs';
import { houseSmg, rackFor } from '../armory.mjs';
import { TRAINING, TRAINING_GUN, trainingLoan, WEAPONS } from '../drone-training.mjs';
import { schemeHeadline, schemeDisplay, centeredNumber, drawSchemeLine, schemeSetupLine } from '../scheme-line.mjs';
import { FAN_SLOTS, droneContact } from '../drone-parts.mjs';
import { moveFreecam } from '../freecam.mjs';
import { backflipPose } from '../trick-hud.mjs';

function bowl() {
  const m = new Match({random:()=>.5}), seat = m.join(), s = m.seats[seat];
  m.mayTrain = () => true;
  m.setWalls([{...slabOf(STAGE_HALF),round:STAGE_HALF}]);
  const original=houseSmg({id:TRAINING_GUN,x:0,z:0});
  m.stageChanged=()=>{
    const gun=m.training && rackFor(STAGE).find(g=>g.id===WEAPONS[m.training.weapon]);
    m.setObjects(gun?[original,{...gun,id:trainingLoan(m.training.weapon),trainingLoan:true}]:[original]);
  };
  m.setStageScheme('practice');
  m.balloons=null;
  const gun=m.items.get(TRAINING_GUN);
  gun.holder=seat;
  Object.assign(s.player,{x:0,y:1.7,z:0,yaw:0,pitch:0});
  m.stepPracticeDrone();
  return {m,s,gun,seat};
}

function advance(m, ticks) {
  for(let i=0;i<ticks;i++) {m.tick++;m.stepPracticeDrone();}
}

test('pickup is safe and starting a configured scheme presents the weapon before attacking', () => {
  const {m,s,seat}=bowl();
  assert.equal(m.gunSafe,true);
  assert.equal(m.stageScheme,'practice');
  assert.equal(m.snapshot().practiceDrone,undefined);
  assert(!m.startTraining(seat,{goal:0},'Indigo'));
  const seen=new Set();
  assert(m.startTraining(seat,{weapon:'Shotgun',goal:2},'Indigo'));
  const loan=m.items.get(trainingLoan('Shotgun'));
  assert(loan.awayUntil);
  for(let i=0;i<HZ*4;i++){
    if(i<3*HZ) assert.notEqual(m.training.phase,'attack');
    if(i===3*HZ) assert.equal(m.training.phase,'attack');
    seen.add(m.training.phase);
    advance(m,1);
  }
  assert.deepEqual([...seen],['approach','giving','positioning','attack']);
  assert.equal(loan.awayUntil,0);
  assert(loan.scatter);
  assert.equal(loan.holder,seat);
  assert.equal(m.gunSafe,false);
  assert.equal(m.gunSafeFor(m.join()),true);
  loan.holder=seat;
  const d=m.practiceDrone;
  const round={id:1,x:d.x,y:d.y,z:d.z-.6,vx:0,vy:0,vz:20,owner:seat,weaponId:loan.id,safeUntil:m.tick+HZ,born:m.tick,bounces:0};
  m.bullets=[round];advance(m,1);assert.equal(d.dodgeAt,m.tick);assert.equal(m.snapshot().training.action,'Dodging');
  Object.assign(round,{x:d.x,y:d.y,z:d.z-.30});
  m.stepBullets();assert.equal(d.hp,0);
  assert.equal(m.training.kills,1);
  assert(m.snapshot().training.rebuild);
  advance(m,3*HZ);
  m.hitCreature(m.practiceDrone,round,{});
  assert.equal(m.training.phase,'victory');
  advance(m,3*HZ);
  assert.equal(s.trainingResult.name,'Indigo');
  assert.equal(s.trainingResult.result,'won');
  assert.deepEqual(m.snapshot().stowedDrones,[seat]);
  assert.equal(m.snapshot().practiceDrone,undefined);
  assert.equal(m.snapshot().friendlyDrones,undefined);
  assert.equal(m.gunSafe,true);
});

test('only a real thrown weapon hit on your piloted drone starts the one-hit scheme', () => {
  const {m,s,seat,gun}=bowl();
  const pilot = {...m.trainerSpot(s.player,3.2,70), eye:'pilot', ownerSeat:seat, name:'Cobalt', yaw:0};
  m.watchers = [pilot];
  function toss(sight) {
    gun.holder=seat;
    m.useItem(s,{use:true,drop:true,sight});
    for(let i=0;i<HZ && !m.training;i++){m.tick++;m.stepItems();m.stepPracticeDrone();}
  }
  toss({x:6,y:1.5,z:0});
  assert.equal(m.training,null);assert(m.gunSafe);
  let denials=0;
  m.trainingDenied=owner=>{assert.equal(owner,seat);denials++;};
  delete m.mayTrain;
  assert.equal(m.startTraining(seat,{goal:3},'Cobalt'), false);
  toss(pilot);
  assert.equal(m.training,null);assert(m.gunSafe);
  assert.equal(denials,1);
  m.mayTrain = () => true;
  toss(pilot);
  assert.equal(m.training.name,'Cobalt');
  assert.equal(m.training.kills,1);assert(m.training.oneHit);
  assert(!m.gunSafe);
  advance(m,3*HZ);
  const d=m.practiceDrone;
  assert.equal(d.hp,1);
  m.hitCreature(d,{owner:seat,weaponId:gun.id},{});
  assert.equal(m.training.kills,2);
});

test('empty magazines trigger repeat handoffs without losing the goal or pending hits', () => {
  const {m,s,seat}=bowl();
  m.startTraining(seat,{weapon:'Railgun',goal:3},'Hizo');
  advance(m,HZ*3);
  const loan=m.items.get(trainingLoan('Railgun')), full=loan.ammo;
  const hit={owner:seat,weaponId:loan.id};
  // A spent magazine on the takedown that starts a rebuild.
  m.hitCreature(m.practiceDrone,hit,{});
  for (let delivery=0;delivery<2;delivery++) {
    loan.ammo=1;
    m.useItem(s,{use:true});
    assert.equal(loan.ammo,0);
    m.bullets=[hit];
    advance(m,HZ*4);
    assert.equal(m.training.phase,'attack');
    m.bullets=[];
    advance(m,1);
    assert.equal(m.training.phase,'resupply');
    assert.equal(m.gunSafeFor(seat),false);
    advance(m,HZ*3);
    assert.equal(m.training.phase,'attack');
    assert.equal(m.training.kills,1);
    assert.equal(m.training.goal,3);
    assert.equal(m.training.name,'Hizo');
    assert.equal(s.trainingResult,undefined);
    assert.equal(m.held(seat),loan);
    assert.equal(loan.ammo,full);
  }
  // The winning last round takes precedence over the next delivery.
  m.training.kills=2;
  m.practiceDrone.hp=1;
  loan.ammo=0;
  m.hitCreature(m.practiceDrone,hit,{});
  s.player.alive=false; // A fall during the victory lap cannot undo the win.
  advance(m,HZ*3);
  assert.equal(s.trainingResult.result,'won');
});

test('a fallen player still ends the scheme', () => {
  const {m,s,seat}=bowl();
  assert(m.startTraining(seat,{goal:5},'Indigo'));
  assert.equal(s.trainingResult,undefined);
  s.player.alive=false;advance(m,1);
  assert.equal(s.trainingResult.result,'failed');
  assert.equal(m.training,null);assert(m.gunSafe);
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


test('individual scheme fans disappear, weaken flight, and the fourth loss counts one Gib', () => {
  const {m,seat}=bowl();
  m.startTraining(seat,{weapon:'Railgun',goal:2,rule:'Thrown finish'},'Hizo');
  advance(m,3*HZ);
  const d=m.practiceDrone,gun=m.held(seat);
  Object.assign(d,{x:3,y:3,z:3,yaw:90});
  const dir={x:0,y:-1,z:0};
  for (const [i,[sx,sz]] of FAN_SLOTS.entries()) {
    const origin={x:d.x+sz*.24*1.4,y:4,z:d.z-sx*.24*1.4};
    assert.equal(droneContact(origin,dir,d,5,1.4).fan,i);
    m.railShot(origin,dir,seat,gun.id);
    assert.equal(d.lostFans & (1<<i),1<<i);
    assert.equal(droneContact(origin,dir,d,5,1.4).distance,Infinity);
    assert.equal(m.training.kills,i===3?1:0);
  }
  advance(m,3*HZ);
  assert.equal(m.practiceDrone.lostFans,0);
  const c={x:0,y:8,z:0,yaw:0,pitch:0},input={fwd:1,right:0,up:0};
  const healthy=moveFreecam(c,input,.1), damaged=moveFreecam(c,{...input,lostFans:7,time:1},.1);
  assert(damaged.z<healthy.z && damaged.y<healthy.y && damaged.x!==healthy.x);
});

test('free skate has no companion at spawn or after the player moves', () => {
  const {m,s,seat}=bowl();
  for (const z of [0, 8]) {
    s.player.z=z;
    advance(m,HZ);
    const snap=m.snapshot();
    assert.equal(snap.friendlyDrones,undefined);
    assert.equal(snap.practiceDrone,undefined);
    assert.equal(m.headTarget('friendly-'+seat),undefined);
  }
});

test('piloted drones remain independent in free skate', () => {
  const {m,seat}=bowl(), gun=m.items.get(TRAINING_GUN);
  const watcher={eye:'pilot',x:5,y:3,z:5,yaw:0,ownerSeat:seat};
  m.watchers=[watcher,{eye:'other',x:9,y:3,z:8,ownerSeat:null}];
  assert.equal(m.snapshot().friendlyDrones,undefined);
  m.railShot({x:5.24,y:4,z:5.24},{x:0,y:-1,z:0},seat,gun.id);
  assert.equal(watcher.lostFans,4);
  assert.equal(m.watchers.length,2);
  m.railShot({x:5,y:4,z:5},{x:0,y:-1,z:0},seat,gun.id);
  assert.deepEqual(m.watchers.map(w=>w.eye),['other']);
});

test('scheme countdown, score and clock share the same layout across activities',()=>{
  for(const name of ['TRAIN','RAX BALL']) {
    const card=elapsedTicks=>schemeDisplay({name,progress:'0/1',action:'Kick it back in first',elapsedTicks,width:100,unit:1});
    for(const i of [0,1,2]) {
      const line=card(i*HZ);
      assert.equal(line.digit.spans[0].text,String(3-i));
      assert.ok(line.width<=100);
      assert.equal(line.title.spans[1].text,'0/1');
    }
    assert.equal(card(3*HZ).digit,null);
    assert.match(card(70*HZ).title.spans.at(-1).text,/1:07/);
  }
  for (let i=1;i<=10;i++) {
    const number=centeredNumber(i,3,1), edges=[];
    drawSchemeLine((x,y,z,w)=>{if(!z)edges.push(x,x+w);},number,number.offset,0,0);
    assert.ok(Math.abs(Math.min(...edges)+Math.max(...edges))<=1);
  }
  assert.equal(schemeHeadline({phase:'attack',weapon:'SMG'},null,false).action,'Pick up SMG');
});

test('Train edits one line at HUD size and keeps the selected field in a narrow split',()=>{
  const menu={weapon:'Shotgun',goal:12,row:2};
  const full=schemeSetupLine(menu,true,640,1);
  assert.equal(full.spans.map(s=>s.text).join(''),'SET | Weapon Shotgun | Gibs 12 | Start | Back');
  assert.deepEqual(full.fields.map(f=>f.index),[0,1,2,3]);
  for (const row of [0,1,2,3]) {
    const line=schemeSetupLine({...menu,row,restart:true},true,120,1,true);
    assert.equal(line.unit,1);
    assert(line.width<=120 && line.fields.some(f=>f.index===row));
    assert(line.fields.every((f,i)=>!i || f.x>=line.fields[i-1].x+line.fields[i-1].w));
  }
  const locked=schemeSetupLine(menu,false,120,1);
  assert.equal(locked.spans[0].text,'Sign in to train');
  assert.equal(locked.fields.length,0);
});
