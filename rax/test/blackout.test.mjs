import test from 'node:test';
import assert from 'node:assert/strict';
import { BLACKOUT, REVOLVER, battlefield, fieldCommand, fieldSpawn, fieldWord, zombieField, revolverId } from '../battlefields.mjs';
import { CFG, MAX_PLAYERS, STAGE, HZ, halfOf, placeFor, roofBoxes, surfaceHit } from '../world.mjs';
import { PARTITIONS } from '../partitions.mjs';
import { ZombieWaves } from '../zombie-waves.mjs';
import { Match } from '../match.mjs';
import { rackFor } from '../armory.mjs';
import { pumpHouse } from '../blackout-art.mjs';
import { pumpBeam, darkOff } from '../blackout-light.mjs';
import { BlackoutBlood, wetFloor, bloodFlight } from '../blackout-blood.mjs';

const key=BLACKOUT.key, field=battlefield(key);
function game(n=1) {
  const m=new Match();
  m.half=halfOf(key);
  m.setWalls(roofBoxes(m.half,key));
  m.spawnAt=seat=>fieldSpawn(field,seat,CFG.eyeHeight);
  m.survival=new ZombieWaves(field);
  m.setObjects(rackFor(key));
  for(let i=0;i<n;i++) m.join();
  m.step();
  return m;
}
const advance=(m,n)=>{for(let i=0;i<n;i++) m.step();};
const north={x:0,y:0,z:1};

test('Blackout has a sealed roof, five waves and an isolated room for all sixteen seats',()=>{
  assert.equal(placeFor(key,true),key);
  assert.equal(fieldWord(key),key);
  assert.equal(zombieField(key),BLACKOUT);
  assert.equal(fieldCommand('/blackout',STAGE,STAGE),key);
  assert.equal(fieldCommand('/zombies blackout',STAGE,STAGE),key);
  assert.equal(fieldCommand('/zombies',key,STAGE),key);
  assert.equal(fieldCommand('/bowl',key,STAGE),STAGE);
  assert.ok(!PARTITIONS.some(p=>p.key===key));
  const m=game(MAX_PLAYERS), w=m.survival;
  assert.equal(m.count,16);
  const players=m.seats.map(s=>s.player);
  assert.equal(new Set(players.map(p=>m.held(p.seat)?.id)).size,16);
  for (const p of players) {
    const gun=m.held(p.seat);
    assert.ok(revolverId(gun.id));
    assert.equal(gun.ammo,6);
    assert.equal(p.y,CFG.eyeHeight);
    assert.ok(surfaceHit(p,{x:0,y:1,z:0},7,m.objects,0,m.half,null,m.slab));
    const paths=w.paths;
    paths.aim([p]);
    assert.ok(paths.map.entries.every(at=>paths.parent[at.id]>=0));
  }
  w.start(m,players);
  assert.equal(w.foes.length,16);
  assert.equal(w.snapshot().total,5);
  for(const z of w.foes) assert.ok(players.every(p=>Math.hypot(z.x-p.x,z.z-p.z)>2));
  const meshes=pumpHouse(field);
  assert.equal(meshes.length,field.boxes.length);
  assert.ok(meshes.every(mesh=>mesh.length%18===0 && mesh.length>0 && mesh.every(Number.isFinite)));
});

test('six shots, the cylinder reset and X never drop or duplicate the revolver',()=>{
  const m=game(), player=m.seats[0].player, gun=m.held(0);
  const step=Math.round(REVOLVER.interval*HZ), reload=Math.round(REVOLVER.reload*HZ);
  const fire=()=>m.useItem(m.seats[0],{use:true,yaw:0,pitch:-25});
  const load=()=>m.useItem(m.seats[0],{drop:true});
  load();
  assert.ok(!gun.reloadUntil);
  for(let i=0;i<6;i++) {
    fire();
    fire();
    assert.equal(gun.ammo,5-i);
    if (i<5) advance(m,step);
  }
  assert.equal(gun.reloadUntil,m.tick+reload);
  advance(m,reload-1);
  fire();load();
  assert.equal(gun.ammo,0);
  m.step();
  assert.equal(gun.ammo,6);
  fire();load();
  assert.equal(gun.ammo,5);
  assert.equal(gun.reloadUntil,m.tick+reload);
  advance(m,reload);
  assert.equal(gun.ammo,6);
  assert.equal(m.held(0),gun);
  assert.ok(player.alive);
  fire();load();
  m.leave(0);
  assert.ok(!gun.reloadUntil);
  assert.equal(gun.holder,-1);
  assert.equal(gun.ammo,6);
});

test('opening silhouette is visible and a brute takes three body shots or one headshot',()=>{
  const m=game(), w=m.survival, p=m.seats[0].player, weaponId=m.held(0).id;
  w.start(m,[p]);
  assert.ok(Math.abs(w.foes[0].x)<.5 && w.foes[0].z>0);
  w.wave=2; w.foes=[]; w.start(m,[p]);
  const hit=(z,y)=>m.hitCreature(z,{weaponId,owner:0,x:z.x,y:z.y-y,z:z.z},north);
  const brutes=w.foes.filter(z=>z.kind==='brute');
  hit(brutes[0],.69);
  assert.equal(brutes[0].shots,3);
  hit(brutes[0],.69);
  assert.equal(brutes[0].shots,1);
  hit(brutes[0],.69);
  assert.equal(w.kills,1);
  hit(brutes[1],0);
  assert.equal(w.kills,2);
  const event=m.events.findLast(e=>e.type==='gib');
  assert.equal(event.blackout,'brute');
  assert.equal(event.zone,'head');
  assert.ok(m.stains.length>=5);
  const blood=new BlackoutBlood();
  blood.hit(event,25);
  let parts=0;
  const draw=(mesh,...args)=>{
    assert.ok(mesh.length>0 && mesh.every(Number.isFinite) && args.every(Number.isFinite));
    parts++;
  };
  draw(wetFloor(m.stains));
  for(const t of [26,240,660,1750]) blood.draw(draw,t);
  assert.ok(parts>36);
  assert.equal(blood.drops.length,0);
  blood.clear();
  assert.equal(blood.bodies.length+blood.marks.length,0);
});

test('the flashlight only casts silhouettes ahead, and spray lands on the nearest pier or floor',()=>{
  const origin={x:3.65,y:1.4,z:0}, eye={...origin,forward:north,light:1};
  const foes=[{...origin,z:8},{...origin,z:-1},{...origin,z:2,kind:'brute'}];
  const beam=pumpBeam(eye,foes,0);
  assert.equal(beam.length,darkOff.length);
  assert.equal(beam[6],2);
  assert.equal(beam[10],8);
  assert.equal(beam[15],0);
  assert.equal(pumpBeam({...eye,light:0},foes,0)[7],0);
  const shot=bloodFlight(origin,{...north,z:12},field.boxes);
  assert.equal(shot.wall.field,'pier');
  assert.ok(Math.abs(shot.end*12-3.96)<.001);
  const fall=bloodFlight(origin,north,field.boxes);
  assert.ok(!fall.wall && Math.abs(4.905*fall.end**2-origin.y)<.001);
});
